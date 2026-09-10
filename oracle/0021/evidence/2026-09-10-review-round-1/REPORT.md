<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review round 1 — three HIGH, all confirmed, all repaired

Independent read-only reviewer (Fable), pin `99e309a1`, range
`0a84d185..99e309a1`. **The review was right on every HIGH.** I verified each
against source and by execution before repairing; none was disputed.

## H1 — R01 was not closed

The catalogue names three sites; I had repaired one. `agent_supervisor.py`'s
`finally` read `if proc.poll() is None: terminate_process_group(...)` — it
terminated only a still-running **leader**. A child that forked a same-group
sleeper and exited 0 made `poll()` return 0, so nothing was signalled, and
`wait_process_group_gone`'s answer was **discarded**. `run_supervised` returned
`exit_code=0`, `stop_reason=None` with the orphan alive — the sentence R01 is
named by. Repairing the predicate alone bought a silent 5-second pause before
returning the same wrong answer.

**Repaired.** The group is terminated whenever any member remains, absence is
then proven, and the proof is carried on `SupervisorResult.group_cleanup_proven`.
Measured: `elapsed 5.28s → 0.22s`, `ORPHAN SURVIVES → group cleaned before
return`.

**A census that cannot be taken does not authorise a signal.** This repository
has already graded *"a kill authorised by resemblance"* a HIGH. Unknown is
reported (`group_cleanup_proven=False`), never acted on.

The reviewer also found the control was measuring the **proxy**, not the
supervisor, which is why repairing the predicate turned it green. Two new
controls assert about `run_supervised` itself, and one covers the TERM-ignoring
child that AC1 named and no test exercised.

## H2 — R05 was not closed

`REACHABILITY-AND-GC.md` §5 puts weak activation and waiter tracing in **one**
`repeat … until not changed` loop. Deferring the clear was not that: a weak key
marked by a wait edge never had its **value** traced, so the record stayed
ACTIVE while its value was treated as garbage — and a waiter on that value got a
false `BLOCKED_INDEFINITELY`. One edge beyond DEAD-009, which checks
`weak.state()` and `marked(fiber)` and never looks at the value.

**Repaired.** `SemanticPass.activateWeaksAgainst` runs one activation round
against a caller's mark set, and `DeadlockPass` iterates it *with* the wait
edges to a joint fixed point.

**DEAD-010** reproduces it: without the joint activation,
`valueMarked=false waiterOnValueMarked=false falseBlocked=true` — exactly the
reviewer's measurement.

**DEAD-011** is the positive control that was missing entirely. The reviewer
found that deleting `clearInactiveAgainst` left every case green — DEAD-009 and
DEAD-010 both assert a weak is *not* cleared, so nothing distinguished the
repair from never clearing. DEAD-011 requires a genuinely unreachable key to be
cleared exactly once, and it goes red when the clear is removed.

## H3 — `least_successful` failed open

`if reported not in _STATUS_RANK: return derived`, and the report is loaded only
when `derived` is `"completed"`. So an unrecognised child verdict resolved to
**success** — R03 verbatim, reachable by adding one value to the schema's enum.
My docstring called that "not trusted"; it was the opposite.

**Repaired**: unknown → `"failed"`. And `test_every_schema_status_is_ranked`
binds `_STATUS_RANK` to the schema enum, so the hand-copied set can no longer
drift silently.

## A repair-introduced defect, found while fixing H1, and a second inside it

Removing `proc.poll()` from the `finally` removed the **reap**. The leader
became a zombie, a zombie appears in a pgid census, so cleanup looked unprovable
on every ordinary exit — two consecutive 5-second waits, breaking
`test_sigterm_handler_pattern_reaps_child` (3/3 fail, 3/3 pass before). Restored
the reap and excluded zombies: a zombie holds no handle and mutates nothing.

Then the zombie filter itself was wrong. `ps -eo pid=,pgid=,state=` prints an
**empty** state for a process mid-transition — measured on a reparented orphan:
`"29707 29692      /nix/store/…"`. Splitting into three fields and requiring
three **silently dropped that member**, so the census missed the exact runaway
it exists to find. Now parsed with `maxsplit=2`, taking the two fields that are
always present, with a missing state treated as **live**: unknown fails toward
alive, never toward gone.

Positional parsing of an optional column is this repository's dominant defect
class again, inside the fix for it.

## State

    reproduce.py       all seven DOES NOT REPRO
    foundation-tests   Ran 168 tests, OK
    deadlock check     rc=0, 11 of 11, r7_unseen=0
    reachability verify rc=0, oracle_disagree=0, r7_unseen=0
    stack check        rc=0

The reviewer's MEDIUM and LOW findings are recorded and not yet addressed.
