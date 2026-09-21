<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0024 — freeze

Written at activation (W0.1, 2026-09-22). Feeds Goals 0011 and 0013; does not
claim primop completeness beyond the named families.

## 1. Scope

Primop calling ABI extension (`Spec` reps, reference lanes, `State#`, unboxed
tuple results), `BLOCK` resume point (RC-2), consumption of the generated
primop table (W0.5), conformance harness (W0.6), and per-family differential
corpora (exception, concurrency/STM, memory) with structural-shape census.
Includes D5 `target_defined` rows and D6 class/method/pool limits.

Out of scope: primop completeness beyond named families (Goal 0013); boot
libraries (Goal 0013); lock granularity (Goal 0018); full V3 JSTG beyond W0.9.

## 2. Pins

- Operator decisions: `docs/research/OPERATOR-DECISIONS-2026-09-22.md` (D3, D5, D6)
- Wave plan: `goal-prompts/GOVERNOR-2026-09-22-WAVE-PLAN.goal`
- Evidence owed annotations on Goals 0006 (AC4), 0007, 0008, 0009
- Goal 0011 AC-STATUS re-graded under D1; completion path cites this goal's
  memory families

## 3. Interface freeze dependencies

Compiler ABI edits require W0.8 freeze. Primop table and conformance harness
require W0.5 and W0.6 tips integrated (or this goal's WPs blocked on those).

## 4. Protected surfaces

Accepted ADRs; frozen Goal 0005–0007 corpora (extend only via conformance
importer rules); `oracle/0010/model/` reference model; INV-TEST-001/003.
