<!-- SPDX-License-Identifier: Apache-2.0 -->
# W1.2-O2T-r2 evidence

**Branch:** `agent/grok/w1.2-o2t-r2`  
**Base:** `6e0b771c`  
**Authority:** `coord/verdicts/W1.2-O2T-54c10b98.md` (DO-NOT-INTEGRATE repair)

## OT-1 (throwTo unbound → postToOwner; loud ready)

- `Scheduler.throwTo`: `onOwner = owner != null && owner == currentThread()`; unbound
  routes via `postToOwner(MessageThrowTo)` (inbox until owner binds/drains).
- `ready()` returns `boolean` (false on unbound/foreign/DONE/BLOCKED) — loud to caller.
- Call sites audited: `applyThrowToMessage`, `runOne` (YIELD), STM resume arms, `throwTo`
  (throws if bound owner ready refuses after deliver).
- OwnershipCheck probes: OT-1 P1 (unbound), P2 (bound cap0 → idle cap1), + (bound same-cap).

## OT-2 (unbind in finally; ≥40×)

- `Scheduler.runCapabilityLoop(capId, body)` binds, runs body, unbinds in `finally`.
- Pool loops in `OwnershipCheck.realThreadTwoCapValueConservation`,
  `ot2PoolLoopUnbindsInFinally`, and `MVarCheck.nxnTwoCapValueConservation` use it.
- `ot2-stress-ok 40/40` (`OwnershipCheck --ot2-stress 40`) — see `ot2-stress-40.log`.

## OT-3 (mutations)

- Re-cut: `delete-owner-drain.patch`, `ready-enqueue-blocked.patch`.
- Added: `d1-bind-read-then-write.patch`, `d2-drop-unbound-ready-refuse.patch`.
- Registry: `scripts/rts_mutation_check.py` MUTANTS map (required to run D1/D2).
- Evidence: `rts-mutation-check.log` + per-mutant `.log`/`.rc` under this dir.

## Collateral

- `MVarCheck.nxnTwoCapValueConservation` updated for loop-binding unbind (called from
  OwnershipCheck; required for OwnershipCheck green under O2T-D2).
- Unbound `SchedCheck`/`RtsIfaceCheck.throwTo` now get `"blocked"` + inbox (must
  `bindCarrier` before sync deliver). Follow-up outside this allowlist if gates need it.

## Gate

- `ownership-ok 32` — `ownership-check.log`
- `ot2-stress-ok 40/40` — `ot2-stress-40.log`
- `rts-mutation-check: N mutants RED` — `rts-mutation-check.log`
