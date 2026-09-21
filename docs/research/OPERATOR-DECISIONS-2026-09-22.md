<!-- SPDX-License-Identifier: Apache-2.0 -->
# Operator decisions — 2026-09-22

Record of decisions made by the operator on 2026-09-22. Source:
`goal-prompts/GOVERNOR-2026-09-22-WAVE-PLAN.goal` §2. Do not re-ask.

- **D1.** Void the Goal 0010 signing at `9060cffe`. Goal 0010 returns to `active`
  and completes through Goal 0023 plus differential evidence. Goal 0011 stays
  `active`; re-grade `oracle/0011/AC-STATUS.md` honestly (MM-1..MM-7); it completes
  only with compiler wiring and a differential corpus.
- **D2.** Wait/wake design: the ownership model of design revision 3 with
  **Option 4 fiber rules from day one** (each fiber is owned by one capability;
  every cross-capability effect on a fiber — wake, throwTo, value hand-off
  completion — is a message through one `postToOwner` funnel, applied by the owner
  at a semantic safe point) and **one single lock for all shared objects** (MVar,
  TVar, timer and NIO registries) as the first implementation. Lock granularity is
  deferred to Goal 0018. Activate the draft as **Goal 0023**.
- **D3.** One reachability goal before Goal 0012, **Goal 0024**: primop calling
  ABI (reference lanes, `State#` token, operand and result reps in `Spec`), the
  `BLOCK` resume point (RC-2), one generated primop table, then the exception,
  concurrency, STM, and memory primop families, each with a differential corpus.
  Goals 0006 (AC4), 0007, 0008, 0009 record "evidence owed to Goal 0024".
- **D4 + D10.** Retire `backend/` (first port `backend/tests/plant`, confirm the
  two Admission refusals from `0ab58451`/`b2e2d326`, remove the FE-14
  `boundary.py` coupling). Add `make worktree-bootstrap` that COPIES the untracked
  gate inputs (never a `.cache` symlink).
- **D5.** Add the `target_defined` profile section with the 11 measured rows
  (`02-admission-primops.md`), each pinned by a differential case.
- **D6.** Class/method/constant-pool limits: pre-check, owner attribution, class
  sharding. Lives in Goal 0024's compiler slice.
- **D7.** Bootlib strategy ADR before Goal 0013: `bignum-native`; JVM-native
  device layer (NIO file I/O, `java.nio.charset`, errno shim) with a short named
  list of real downcalls; `foreign import prim` partitioned into RTS-intrinsic /
  target-defined / profile-excluded / refused; revise Goal 0013's criteria
  (including the pending criterion-94 item) BEFORE activation. Goal order
  0013 → 0014 → 0015 stays.
- **D8.** Accept the ADR 0013 amendment for recursive Pap groups after one fresh
  adversarial review of its text.
- **D9.** FULL WAVE PLAN. Up to **6 write agents + 3 read-only reviewers**;
  several goals active at once; "never parallelise across an unfrozen interface"
  replaces "never parallelise dependent goals"; two-tier gate; per-module
  manifests and review clocks; one lease file per run. Record as an ADR and
  amend `AGENTS.md`, `GROK_HANDOFF.md`, `docs/operations/MULTI-AGENT-ORCHESTRATION.md`
  accordingly (this decision is the operator approval those documents require).
- **Autonomy.** Drive through. Register and activate goals, accept ADRs that
  follow these decisions, integrate reviewed branches, sign goals when the
  definition of done holds. Come back to the operator ONLY for: a changed
  acceptance criterion beyond what is listed here, a new architectural fork, a
  stop condition, a resource hard-cap breach, or anything that would weaken a test
  or an oracle.
