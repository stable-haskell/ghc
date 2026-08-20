# Goal 0007 — Productionize the Explicit Stack and Synchronous Exception Semantics

- **Status:** blocked
- **Mode:** RTS implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0006
- **Phase:** Phase C — sequential semantics
- **Created:** 2026-08-20

## Context

Goal 0006 may use a minimal update frame, but all semantic continuation kinds now need a versioned explicit segmented stack. This must be productionized before asynchronous delivery or scheduler blocking, and before direct-call optimization can expand.

## Objective

Implement typed segmented Haskell stacks, all sequential continuation/update/catch/mask/apply frames, logical stack limits, synchronous exception unwinding, stack capture/source metadata, and safe-point live-state assertions.

## Hypotheses or required outcomes

- Versioned frame shapes and segmented storage.
- Push/pop/underflow/overflow and root enumeration.
- Case/return/update/apply/catch/mask/profile/capture frames.
- Haskell exception values and explicit unwinder.
- Catchable/configurable logical StackOverflow independent of JVM stack.
- Stack capture/IPE-like diagnostics.
- Live semantic state verifier at every bounce/safe point.

## Pre-execution reconciliation gate

1. Read `AGENTS.md`, accepted ADRs, architecture/operations/testing documents, this goal, prerequisite completion records, and relevant Git history.
2. Verify every prerequisite goal is complete in `state/goal-state.json` and its final commit/artifact hashes match its completion record.
3. Run `make doctor`, `make review-status`, `make resources`, `make check`, and `make ready` from a clean `master` checkout.
4. Complete the 50-commit review first if due.
5. Fill in and commit an interface/path/ownership map for existing relevant code before broad changes.
6. Freeze any oracle inputs, thresholds, seeds, expected outputs, profile/source manifests, and decision criteria that this goal uses.
7. Mark this goal `active` in a dedicated commit. Do not alter its acceptance criteria after implementation results are visible except through an explicit invalidating revision.

Do not proceed around a failed prerequisite, dirty oracle/profile input, unresolved critical/high finding, broken cleanup path, or resource hard-cap breach.

## Non-goals

- No asynchronous `throwTo` delivery; Goal 0008.
- No multi-capability scheduler; Goal 0009.
- No performance-driven frame elision beyond proven leaf regions.
- No Java throwable as the public Haskell exception representation.

## Protected surfaces

- Frame ABI/version and safe-point invariant.
- Native-GHC oracle/normalizer.
- Direct-call optimization remains conservative.
- Host `StackOverflowError` cannot be treated as normal Haskell overflow.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] Explicit stack/frame runtime and generated frame construction/consumption.
- [ ] Root enumerator and runtime assertion that all live closure references are published at semantic safe points.
- [ ] Synchronous raise/unwind/catch/mask restore implementation.
- [ ] Logical stack limit/configuration and Haskell stack-overflow path.
- [ ] Stack capture, source/IPE summaries, and deterministic diagnostic format.
- [ ] Deep-recursion, every-frame exception, capture, overflow, and hidden-local negative corpus.
- [ ] Frame ABI documentation and migration/version checks.

## Implementation sequence

1. Freeze frame inventory/layout/ABI and live-location contract.
2. Implement segmented stack primitives and primitive/reference slot descriptors.
3. Migrate all existing continuation/update/apply paths off unique Java-frame state.
4. Implement synchronous raise/unwind/catch/mask restoration.
5. Implement logical overflow/underflow and stack capture/source summaries.
6. Instrument semantic safe points with development-mode root/live assertions.
7. Add hidden-local deliberate violation tests and direct-call bounce checks.
8. Run adversarial stack/exception/ABI review.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Writer A: segmented stack/frame storage and unit tests.
- Writer B: synchronous exception/codegen migration in disjoint paths after frame ABI freeze.
- Reviewer: read-only safe-point/live-state/overflow/capture audit.
- Governor owns frame ABI and root contract.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

- [ ] Every sequential semantic continuation uses an explicit frame or a statically proven bounded leaf region.
- [ ] Deep recursion and continuation-heavy programs do not depend on JVM stack depth.
- [ ] Logical stack overflow is raised/caught according to the selected profile; deliberate accelerator-depth exhaustion bounces before host overflow.
- [ ] Synchronous exceptions unwind correctly through every frame kind and restore mask/update state.
- [ ] Stack capture/source summaries are deterministic and derived from explicit frames.
- [ ] Development root verifier rejects a deliberate unique-live-Java-local test at a semantic safe point.
- [ ] Existing Goal 0006 lazy/update/PAP/CAF tests remain green after migration.
- [ ] At least 80 stack/exception differential and state-machine cases pass.
- [ ] No unresolved critical/high semantic stack, root, unwinding, or host-overflow finding.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] Frame push/pop/segment/underflow/overflow units.
- [ ] Every-frame exception injection.
- [ ] 80+ differential stack/exception cases.
- [ ] Deep recursion/host-depth stress.
- [ ] Stack capture/source snapshots.
- [ ] Hidden-local/root verifier negatives.
- [ ] ABI version mismatch tests.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- Any required semantic state remains recoverable only by Java stack inspection.
- Host StackOverflowError is observed in supported deep tests.
- Root enumeration cannot account for generated direct-call/bounce state.

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Freeze frame ABI/live-root contract.
2. Add segmented stack primitives.
3. Migrate continuation/update/apply paths.
4. Add sync exceptions/catch/mask restore.
5. Add overflow/capture/diagnostics.
6. Add root verifier/deep corpus.
7. Review fixes and completion record.

Commit with `Moritz Angermann <moritz@zw3rk.com>` and no LLM/tool attribution. Do not push.

## Completion record

- **Outcome:** pending
- **Prerequisite commits/artifacts verified:** pending
- **Initial active-goal commit:** pending
- **Final commit:** pending
- **Commits:** pending
- **Interfaces and protected paths reconciled:** pending
- **Delegated runs, branches, budgets, and integration verdicts:** pending
- **Independent reviewer and findings:** pending
- **Exact commands and results:** pending
- **Positive/negative/regression/differential/stress tests:** pending
- **Oracle/profile/source/artifact hashes:** pending
- **CPU/RSS/disk/process/model/log use:** pending
- **Infrastructure retries/incidents:** pending
- **Defects and permanent regressions:** pending
- **Architecture/security/licensing decisions:** pending
- **Target-defined/unsupported behavior introduced:** pending
- **Remaining uncertainty:** pending
- **Detached clean-checkout result:** pending
- **Next permitted goal or remediation:** pending
