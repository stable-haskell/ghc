# Goal 0024 — Primop calling ABI, BLOCK resume, generated table, and family corpora

- **Status:** active
- **Mode:** implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0009; Wave 0 inputs W0.5 (primop table), W0.6 (conformance), W0.8 (compiler ABI freeze)
- **Phase:** before Goal 0010/0011 complete; before Goal 0012; feeds Goal 0013
- **Activated:** 2026-09-22 (operator D3)
- **Evidence owed from:** Goals 0006 (AC4), 0007, 0008, 0009 (record "evidence owed to Goal 0024")
- **Freeze:** `docs/testing/GOAL-0024-FREEZE.md`

## Context

Admission/primops review and RTS core review showed: incomplete `Spec`, no
`BLOCK` resume point (RC-2), no generated primop table, and Goals 0008–0011
signed or advanced without compiled-Haskell differential corpora for concurrency
and memory.

## Objective

Extend the primop calling ABI (reference lanes, `State#` token, operand and
result reps in `Spec`), implement the `BLOCK` resume point (RC-2), consume one
generated primop table (W0.5), then land exception, concurrency, STM, and memory
primop families each with a differential corpus and structural-shape census.
Include D5 `target_defined` rows and D6 class/method/pool limits in the compiler
slice.

## Hypotheses or required outcomes

- `Spec` carries reps, reference lanes, `State#`, and unboxed-tuple result shapes;
  PR-3 and PR-7 are closed by construction.
- `Abi.BLOCK` has a resume point; black-hole and other parks do not re-enter the
  issuing block from the top without a snapshot (RC-2).
- One generated table drives admission and stubs; the 240 implemented arithmetic
  rows map exactly.
- Each named family has a conformance corpus with shape census, not ok-line counts.
- D5's eleven measured rows are pinned by differential cases.
- D6 limits: pre-check, owner attribution, class sharding in ClassEmit.

## Pre-execution reconciliation gate

- W0.5, W0.6, and W0.8 tips integrated (or this goal's WPs blocked on those freezes).
- WE/RC ledger ids in scope are named in the Wave 1 WP list of the wave-plan goal.
- Goals 0006 AC4, 0007, 0008, 0009 annotated that differential evidence is owed here.

## Non-goals

- Primop completeness beyond the named families (remains Goal 0013).
- Boot libraries (Goal 0013).
- Lock granularity tuning (Goal 0018).
- Full V3 JSTG contract beyond what W0.9 already landed.

## Protected surfaces

- Accepted ADRs, oracle expected outputs, `oracle/0010/model/` reference model,
  frozen Goal 0005–0007 corpora (extend only via conformance importer rules).

## Deliverables

- ABI/`Spec` extension and Codegen emission for State# and reference lanes.
- RC-2 resume point with failing-first tests.
- Per-family conformance corpora under `conformance/` with census.
- D5 profile section and D6 limit enforcement.
- Completion record listing every in-scope ledger id closed or still open.

## Implementation sequence

See wave-plan Goal 0024 WPs (W0.5/W0.6/W0.8 inputs; Wave 1 ABI, BLOCK resume,
and per-family corpora) in `goal-prompts/GOVERNOR-2026-09-22-WAVE-PLAN.goal`.

## Multi-agent decomposition

File-disjoint WPs under ADR 0014. Single owners of `Spec`, Codegen ABI core,
and Admission primop rules live in W0.8 / Goal 0024 compiler slices. No WP
edits frozen oracle expected outputs (INV-TEST-001).

## Acceptance criteria

1. `Spec` and admission agree with the generated table for every implemented row.
2. RC-2 has a failing-first test that fails on master without the resume point and
   passes with it; black-hole parks do not double-push frames.
3. Exception family (`catch#`, `raise#`, `raiseIO#`, masks) has a differential
   corpus with real Haskell `catch`.
4. Memory families (MutVar, Array, ByteArray, Addr/Stable, atomics) close MM-1
   wiring and the HIGH MM findings owned by those WPs, with differential evidence.
5. Concurrency/STM/delay families land after the corresponding Goal 0023 WPs and
   carry differential corpora.
6. D5 rows and D6 limits are enforced and tested.
7. No CRITICAL/HIGH from the Goal 0024 adversarial completion review remains open.

## Test and evidence matrix

Compiled Haskell vs native GHC through the conformance runner; shape census;
failing-first for RC-2 and each MM/CC id owned here.

## Resource budget

Per wave-plan machine budgets; one heavy gate at a time.

## Escalation and stop conditions

Two failed attempts for the same ABI reason → STOP and adversarial redesign.
Never weaken an oracle or threshold (INV-TEST-003).

## Commit plan

Per Wave 1 WP list in `goal-prompts/GOVERNOR-2026-09-22-WAVE-PLAN.goal`.

## Completion record

- **Outcome:** pending
- **Next permitted goal:** Goal 0010/0011 completion reviews, then Goal 0012
