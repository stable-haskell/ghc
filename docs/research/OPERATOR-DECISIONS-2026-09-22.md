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

## Operator priority — 2026-10-04

The operator explicitly directed the actual main thread and requested this
durable project note: "The goal is to get jvm-ghc to work properly first, and
fix potential nix issues maybe later. But that's at best a secondary goal.
The primary goal is to get jvm-ghc working!"

Prioritize observable milestones in order: full Hello closure exported; the
production runtime startup and compiled Haskell event-manager path working;
actual Hello stdout. Muse remains the sole integrator. Bendano is independent.
No push. Keep Nix-provisioned pinned tools. Nix client sandbox/admission repair
and packaging are secondary unless an exact next-milestone dependency makes
them unavoidable. A reviewed bounded direct producer route may establish
semantic evidence before packaging qualification, under the explicit Goal 0028
scope/order revision and a separately frozen run packet.

This priority is not a waiver: goals, freezes, independent reviews, protected
tests/oracles, resource/retry caps and leased integration gates remain. Preserve
Nix artifact, deriver and oracle-reference tests and report their real results;
do not spoof provenance or declare packaging PASS. Carry accepted unchanged
evidence by exact bindings and review the complete changed delta and affected
assumptions. Do not repeat broad successful suites on identical inputs without
a specific change, failure, required event or unresolved concern. Avoid general
supervisor/dashboard expansion on the Hello critical path.

Next milestone owner: Muse, H1 producer lane. Current blocking dependencies:
a coherent exact Hello source/generated-input/package-DB/argv/output manifest
and a reviewed bounded direct-run packet with fresh admission and owned
cleanup. The retained full208 capture has no complete production lineage; the
old binary and historical UNKNOWN/UNMET resource evidence do not establish
current run qualification. No concrete Nix-client-repair dependency has been
established for this direct semantic milestone. Goal 0028 completion and
packaging qualification remain owed. See the active parallel plan and
`GROK_HANDOFF.md` for the durable restart pointers.
