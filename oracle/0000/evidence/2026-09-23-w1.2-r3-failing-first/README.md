<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.2-r3 failing-first evidence (Addition C / O2T-1)

**Parent tip (named):** `c9bb75b3` — W1.2-r2 DO-NOT-INTEGRATE tip where Decision-1
re-check, owner-only ready, and owner drain were absent or incomplete.

**Repair tip under test:** branch `agent/grok/w1.2-ownership-r3` (delta on
`a7598ed0`).

## Regenerable commands

```bash
# From worktree root, inside nix develop:
EVIDENCE=oracle/0000/evidence/2026-09-23-w1.2-r3-failing-first make rts-mutation-check
```

Scratch exports land under `BUILD_ROOT/mutants/<name>` (default `.build/mutants/`).
Production sources are never patched; each mutant is a fresh copy +
`scripts/rts_mutations/<name>.patch`.

## Mutants (all RED)

| name | patch | named FAIL (asserted) | observed |
|---|---|---|---|
| `delete-take-recheck` | remove under-lock FULL re-check in `MVar.takeOrPark` | `D1: deterministic re-check CONTINUE` | also `D1: lost-wakeup closed (20000 races)` |
| `ready-enqueue-blocked` | `ready()` refuses only DONE | `mut-foreign-ready: production not on runq` | also O2R-4 / O2T-2 foreign |
| `delete-stale-token` | skip stale-token check in `applyWake` | `O2R-2: stale A refused` | also mut-M5 |
| `delete-owner-drain` | remove `drainOwnerInbox` in `step()` | `mut-M1: step drain applies wake` | also F7D-1r2 |

Each `*.log` / `*.rc` beside this note is the OwnershipCheck transcript and
exit code from the command above (rc=1).

## Race detector FN bound

`OwnershipCheck` uses **N=20000** lost-wakeup races (reviewer size).

**FN bound:** against a strand rate ≥ 65/20000 (reviewer's delete-recheck
mutant), P(0 hits in N) ≤ (1 − 65/20000)^20000 ≈ e^{−65} < 10^{−28}.

At the repair tip: **0/20000** strands (see OwnershipCheck
`D1: lost-wakeup closed (20000 races)` + deterministic re-check pin).

## Seed / schedule

Mutations are deterministic source edits (no RNG). The natural race uses
unsynchronized EMPTY-take vs put; the Decision-1 deterministic pin holds
`RtsLock`, starts the taker until `Thread.State.BLOCKED`, puts under the held
lock, then releases — regenerable from `OwnershipCheck.decision1DeterministicRecheck`.
