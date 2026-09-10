<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review round 2 — two HIGH, both confirmed, both repaired

Independent read-only reviewer, pin `1ffceb95`. **Nothing was disputed.** Every
finding was verified against source or by execution before repair.

## H-A — the ledger claimed a green gate that was deterministically red

The H1 repair changed `scripts/agent_supervisor.py` **again**
(`a1246e14` → `ab5beed5`). Five Goal 0020 clearance records still pinned the
old digest, so `test_d9c_one_shot_execution_clearance` failed 4 of 25 — inside
`d9c-attribution-probe-check`, inside `check`, inside `ready`.

**This is the exact consequence Invalidating revision 1 was written to record,
recreated by the very next repair and not recorded.** AC9 and AC10 read PASS
while the gate was red.

The cause is procedural, not technical: after the H1 fix I ran
`foundation-tests` and all three spike gates — **and not `make ready`**. The
final-gate artifact was from the previous pin. Digests updated; suite 25/25 OK.

**The lesson is in the ledger now:** a row claiming a green gate is valid only
against a gate run at that row's own pin.

## H-B — the proof was recorded and never consumed

`SupervisorResult.group_cleanup_proven` had **zero readers** outside the
supervisor and its own tests. `run_agent.run_once` derives status from
`stop_reason` and `exit_code` alone, so a run whose child process group could
not be proven empty was still saved `completed` with rc 0.

That is R01's own sentence — *runaway children can survive successful agent
completion* — alive at the `run_agent` path the catalogue says R01 concerns.
The goal's step 3 and the catalogue follow-up both say **fail**.

**Repaired.** An unproven cleanup now resolves through `least_successful` to
`infrastructure-failure`, applied *after* report resolution so the child's own
report survives the downgrade, with the reason written into
`scope_check.notes`. Mutation-verified: stop consuming the proof and the run
reverts to `completed` and the control goes red.

## MEDIUM — five, all addressed

* **M-A.** The `finally` reaped **before** signalling, and `_kill_one` falls back
  to `os.kill(pid, …)` on ESRCH — aiming a SIGKILL at a pid the kernel had
  freed. Census and signal now happen **before** the reap; the zombie filter is
  what made the early reap look necessary.
* **M-B.** My H1 controls could not detect a lie: a supervisor hardcoding
  `group_cleanup_proven = True` passed all of them, and the TERM-ignoring test
  asserted only *inside* `if process_group_alive(...)`, so on any host where
  SIGKILL works it evaluated nothing. All three now assert against the **kernel**
  (`killpg(pid, 0)`), unconditionally, and a new control forces the one state
  where the honest answer is False — an unavailable census — and additionally
  asserts **no signal is sent**. Mutations now caught: lie ✓, no-KILL ✓, empty
  census ✓.
* **M-C.** **I was wrong to withdraw the two M1 controls.** They are testable:
  fault-inject the `select` so it reports a timeout while the child writes and
  exits; PATH-shadow `make` with a script that closes both descriptors. Both
  shipped, both mutation-verified — deleting the drain reddens the first, and
  removing the EOF guard burns **2.82s of CPU** against a 3s cap in the second.
* **M-D.** The drift guard asserted every live `NIX_` name survives, which fails
  on any host setting `NIX_CONFIG` — the credential vector R02 exists to strip —
  and would have pressured the allowlist toward re-admitting it. Exclusions are
  now **named** in `DELIBERATELY_EXCLUDED` with reasons, and a second test
  asserts no excluded name is actually kept, so the escape hatch cannot become
  the hole.
* **M-E.** Nothing bound `activateWeaksAgainst` to the activation inside
  `SemanticPass.run`. **HRP-012** binds them.

### HRP-012 took three attempts, and the first two failures are the finding

1. **Random graphs alone did not discriminate.** 64 draws all agreed under a
   mutation that swaps the key-conditioned guard for the literal value-only
   reading: random key/value/finalizer picks over 3-8 objects essentially never
   produce the state the two guards disagree on.
2. **A hand-built shape still agreed** — because `markOnly` shares `run`'s
   activation loop and had *already* activated the weak, leaving
   `activateWeaksAgainst` a no-op. The test was comparing `run` with itself.
3. **Correct construction:** the rule is exercised only when a key becomes
   marked *after* the mark phase, which is what a wait edge does. Arm A makes
   the key a root; arm B does not, then adds it to the mark set by hand and
   iterates. Value is a root in both, so the finalizer clause is the only
   difference. Mutation now caught: `run=[f, k, v]` vs `split=[k, v]`.

## LOW — eight

L2 (rank ties) and L6 (the probe measured the repaired proxy, not the kernel)
**repaired**. L1, L3, L4, L5, L8 **declared** in the ledger. L7 **corrected**:
I wrote that the remediation mechanism "already carries three entries"; it held
one, and the second is mine.

**L5 needs the operator.** `test_wait_process_group_gone_is_leader_only` is the
R01 defect stated as a test name. Its body checks something else and still
holds, so it is a stale name rather than a stale test — but the name invites the
regression back. Renaming is a test change.

## Defect count

The reviewer counts at least six introduced by this goal's repairs; the ledger
said four. With M-A and the unrecorded second divergence, **six** is right and
the ledger now says so.

## State

    reproduce.py                    all seven DOES NOT REPRO
    foundation-tests                Ran 175 tests, OK
    deadlock check                  rc=0
    stack check                     rc=0
    reachability verify             rc=0 (HRP-012 N=65 agree=65)
    d9c one-shot clearance          25/25 OK

**A third round is owed**, on a pin containing these repairs. Two rounds have
now each found HIGH in this goal's own work; neither result was disputed.
