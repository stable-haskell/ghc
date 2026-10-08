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

## 5. Synthetic bootstrap addition R4 (PROPOSED; supersedes R3 S5 proposal)

Additive ONLY for the synthetic single-capability `--io` Main/Scheduler
bootstrap. Frozen seam: (1) D1/D4 newRoot validation/publication +
rootDispatchStatus identity map (CONTINUE initial; record before
drains; Exception FAULT; reject foreign); factories/step/Error kept;
(2) D2 pre-shutdown snapshot + retrieval (raw DONE clean 0; USER 1;
FAULT incl. bare 4 + fallback diagnostic; idle/BLOCK/guard 4; no
null-metadata inference); YIELD owned; (3) D3/D5 Scheduler(1),
guarded stepCapability loop (100000 cap, breach 4), bound cleanup,
outer-finally no-throw unbind, bind-conflict 4, ONE cause-wins table
with cleanup-only 0=>4; no H2/FD2 authority; (4) D6 StartupCheck via
Main --io (linked entry reads scheduler/yield fields; parent-failing
reproducer + full matrix + atomicity + binding/dual-failure
controls); SelfCheck/DeviceCheck/launcher kept. S1 exclusions
(primop completeness, boot libraries (Goal 0013), lock granularity,
full V3 JSTG) preserved exactly. Actual Hello, event-manager, BLOCK
pump, timer/NIO, buffering, library JSTG remain out of scope.

## Adoption pointer (ADOPTED 2026-10-08, goal-only)

Adopted with Goal 0024 R4 scope (see goal adoption record for full
composite bindings: R4 27ceee4c + R4D 8d20e5f0 + R4E 8968df35 + R4F
b98fea02; verdicts 65e9129b + 94098f60 + 7c1d335a). Effective D6: R4F
CAF Fiber bridge + host observation (supersedes direct-read wording);
effective D3: guarded snapshots + independent drain/shutdown + outer
unbind. S1 exclusions unchanged. No writer/build until Root freeze.
