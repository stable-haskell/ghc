<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0023 — freeze

Written at activation (W0.1, 2026-09-22). Does not reopen Goals 0006–0009
criteria; those carry "evidence owed" annotations. Goal 0010 signing
`9060cffe` is void (D1).

## 1. Scope

Unify wait/wake under operator D2: Option 4 fiber rules from day one (owner
capability + messages through one `postToOwner`) and one lock for all shared
objects (MVar, TVar, timer and NIO registries). Lock stripes deferred to
Goal 0018.

Out of scope: lock-granularity tuning; packed heap; Java interruption as
Haskell async; emitting concurrency primops (Goal 0024 / 0013); integrating
repair2/repair3.

## 2. Pins

- Protocol note:
  `oracle/0010/evidence/2026-09-21-wait-protocol-design/WAIT-WAKE-PROTOCOL-OPTIONS-r3.md`
- Second design review:
  `oracle/0010/evidence/2026-09-21-wait-protocol-design-independent-review-r2/REVIEW.md`
- Operator decisions: `docs/research/OPERATOR-DECISIONS-2026-09-22.md` (D1, D2)
- Wave plan: `goal-prompts/GOVERNOR-2026-09-22-WAVE-PLAN.goal`
- ADR 0014 (parallel module work) accepted; wait/wake ownership ADR proposed
  under W0.2 (number assigned at promotion).

## 3. Interface freeze dependency

Production edits to Fiber/Dispatcher/park/postToOwner require W0.7 RTS
interface freeze integrated first.

## 4. Oracle / harness

Reference model path (coordinator-owned): `oracle/0010/model/` (INV-TEST-001).
Implementation WPs do not edit it. Trace comparison: inclusion.

## 5. Protected surfaces

Accepted ADRs; frozen oracle expected outputs; repair2/repair3 branches;
`goals/INDEX.md` and `state/goal-state.json` (governor-only).
