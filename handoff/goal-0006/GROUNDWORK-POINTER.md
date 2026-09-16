<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0006 — groundwork research awaiting integration (operator addition, 2026-09-16)

Four research documents were prepared in anticipation of this goal's
activation. They are research drafts, not decisions: each states its own
status, and none edits a goal file, an ADR, an oracle path, or any
implementation surface. Find them under `docs/research/`:

1. `GOAL-0006-GROUNDWORK-JSTG-GAP-ANALYSIS.md` — the JSTG v2 contract needs
   **no amendment** for this goal: thunk-ness, CAF-ness, arity, and recursion
   shape are already inferable from existing fields, the producer already
   emits them, and jstg2 already accepts them. The real work is the named
   refusal arms in `jvm/compiler/.../Admission.java` (table in §3.1) and the
   RTS objects. **Read §5 before touching anything:** `oracle/0005`'s frozen
   negative corpus pins today's refusal diagnostics verbatim, so flipping an
   arm requires the Goal 0005 freeze's invalidating-revision machinery
   (`docs/testing/GOAL-0005-FREEZE.md` §14), not a silent edit.

2. `GOAL-0006-GROUNDWORK-MEMORY-ORDERING-PLAN.md` — the INV-RTS-004
   preparation: a confinement contract to record as this goal's first commit,
   a proposed ordering table for the thunk/indirection/waiter/CAF mutation
   points, and a litmus-harness design that needs no new dependency. The
   ordering commitments themselves are ADR material — adopt them through the
   goal's own freeze step, not by importing the document wholesale.

3. `GOALS-0006-0013-STALENESS-AUDIT.md` — per-goal staleness findings for the
   eight blocked goal files (created 2026-08-20, pre-ADR-0010/0011/0012),
   with proposed replacement text and a 5-commit refresh series. One item
   touches an acceptance criterion (Goal 0013 line 94) and is explicitly
   flagged for the separate-commit-with-rationale procedure. Apply through
   explicit refresh commits; do not edit goal files directly from the audit.

4. Background context, if wanted: `CODEBASE-REVIEW-2026-09-15.md` (the
   implementation review these findings grew out of) and
   `OPERATOR-DECISION-BRIEFS-2026-09-16.md` (three decisions awaiting the
   operator; two of them — backend retirement and F4 granularity — touch this
   goal's prerequisites).

Provenance: produced 2026-09-16 by read-only research subagents, verified
against the tree by independent checking subagents, and left with the
coordinator for review and integration per the governance model (AGENTS.md
rule 6: subagent output is evidence to review, never authority).
