# Goal 0013 — Complete the Selected Primop Surface and Bootstrap GHC Boot Libraries

- **Status:** blocked
- **Mode:** compiler/runtime/library implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0012
- **Phase:** Phase E — language ecosystem
- **Created:** 2026-08-20

## Context

The RTS now has the core semantic substrates, but “modern GHC Haskell” depends on the complete selected `ghc-prim`/boot-library primitive surface and target-specific low-level `base` implementations. Manual ad hoc primop support would miss obscure but observable operations.

## Objective

Generate a complete primop inventory from the pinned GHC profile, implement/classify every required operation, bootstrap the selected boot-library closure on the JVM, and establish machine-generated coverage/claim matrices.

## Hypotheses or required outcomes

- Machine-generated primop inventory and code/test skeletons.
- Implementation or explicit profile classification for every selected primop.
- Bootstrapped `ghc-prim`, required `ghc-internal`, `base`, and immediate boot dependencies.
- Target-specific low-level IO/concurrency/memory/exception modules wired to the RTS.
- Generated support matrix linking primops to tests and known issues.
- Boot-library unit/test suites running in JVM profile.

## Pre-execution reconciliation gate

- Read current AGENTS, this goal, relevant contracts/source and existing evidence.
  Check the concrete data/interface prerequisites of the selected slice; whole
  prerequisite-goal completion is required for final claims where specified,
  not for independent preparation or implementation that does not consume it.
- Reconcile current owners and changed paths. Preserve pins, independent expected
  results and acceptance meaning. Keep a short existing status note.
- Use the focused check needed for the change. Reuse applicable results and run
  broader relevant checks once on an assembled batch. `make ready` and release
  matrices belong to explicit qualification, not routine BUILD preflight.
- No commit-count review clock, approval packet, compulsory clean-master reset
  or ritual doctor/resources/check suite. Use environment/resource checks when
  there is an actual uncertainty. Preserve user changes and hard resource limits.

Do not proceed around a failed prerequisite, dirty oracle/profile input, unresolved critical/high finding, broken cleanup path, or resource hard-cap breach.

## Non-goals

- No TH worker; Goal 0014.
- No ordinary external C package campaign; Goals 0015–0016.
- No silent scalar/vector/performance equivalence claim.
- No unsupported primop stub returning a plausible value.

## Protected surfaces

- Pinned primop source inventory and support classification schema.
- Oracle expected results/normalizers.
- Compatibility contract classifications.
- Generated inventory changes require source-pin evidence.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] Primop extractor/generator and versioned inventory.
- [ ] Runtime/backend implementations organized by semantic family.
- [ ] Positive/negative/differential tests for every supported primop family and individual edge cases.
- [ ] Explicit target-defined/no-op/scalarized/profile-specific/unsupported classifications with diagnostics.
- [ ] Boot-library patches/overrides and build graph.
- [ ] JVM versions of selected low-level IO/concurrency/memory modules.
- [ ] Generated coverage dashboard/matrix and zero-unclassified check.
- [ ] Boot-library test and smoke program suite.

## Implementation sequence

1. Extract and freeze the complete primop list/signatures/attributes from pinned GHC.
2. Classify operations by runtime subsystem and generate missing implementation/test failures.
3. Implement in bounded families, preserving regression tests and memory/safe-point attributes.
4. Build `ghc-prim` and minimal boot packages incrementally; patch target-specific internals narrowly.
5. Run native differential/property/ABI tests by family.
6. Build the selected `base` closure and run its applicable tests.
7. Generate support/known-limit matrix and scan for unclassified/stub operations.
8. Run fresh semantic/library review and detached bootstrap.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Multiple sequential writer slices by non-overlapping primop family (numeric, arrays, concurrency, weak/stable, compact, profiling/inspection). Maximum two concurrent only when runtime files are disjoint.
- Separate writer for boot-library target modules/patches after primop interfaces freeze.
- Oracle/reviewer owns inventory completeness and differential cases.
- Governor owns classifications and zero-unclassified gate.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

- [ ] Primop inventory exactly matches the pinned GHC source profile and is reproducibly generated.
- [ ] Every inventory entry is implemented, explicitly target-defined/profile-specific, or unsupported with a compile-time diagnostic and rationale; none is unclassified or a silent placeholder.
- [ ] Every supported primop maps to at least one test; risky edge/memory/blocking operations have family-specific positive/negative/differential/stress coverage.
- [ ] Zero-width state and flattened products/sums preserve the JSTG/JVM ABI.
- [ ] Bootstrapped `ghc-prim` and selected boot-library closure build from clean checkout.
- [ ] Applicable boot-library tests and at least 200 representative base-level programs pass under the JVM profile.
- [ ] Unsupported native-layout/Cmm/foreign-prim surfaces fail precisely rather than link incorrectly.
- [ ] Generated support matrix and docs are consistent with inventory/tests.
- [ ] No unresolved critical/high primop misclassification, silent stub, boot-library semantic, or profile finding.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] Generated inventory/source diff.
- [ ] Per-family primop unit/differential/property/stress.
- [ ] Unsupported/profile diagnostics.
- [ ] Boot-library package tests.
- [ ] 200+ representative base programs.
- [ ] Zero-unclassified/stub scanner.
- [ ] Detached clean bootstrap.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- Primop source attributes cannot be extracted reliably.
- A required specified primop needs an unapproved private/native mechanism.
- Boot-library patches alter public semantics to hide missing RTS behavior.
- Inventory/support matrix cannot be made complete.

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Add primop extractor/inventory/generation.
2. Implement pure numeric/representation families.
3. Implement memory/atomic/array families.
4. Implement concurrency/exception families.
5. Implement weak/stable/compact/inspection families.
6. Bootstrap ghc-prim/ghc-internal/base target modules.
7. Add full matrices/tests and fix review.
8. Completion record.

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
