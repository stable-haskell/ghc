# Goal 0004 — Build the Verifier-Safe JVM Backend Kernel

- **Status:** blocked
- **Mode:** backend implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0001, Goal 0003
- **Phase:** Phase B — compiler spine
- **Created:** 2026-08-20

## Context

With a validated JSTG contract, the backend needs a deterministic JVM IR, class/module/symbol layout, block ABI, result banks, splitting, verifier integration, and runtime bootstrap. This goal intentionally avoids broad Haskell semantics so bytecode and linking failures are isolated.

## Objective

Implement a deterministic JSTG-to-classfile kernel capable of emitting and loading verifier-correct modules, static descriptors, strict blocks, primitive operations, and a minimal launcher/runtime context while enforcing class/method/pool limits.

## Hypotheses or required outcomes

- JVM IR separate from JSTG and bytecode-library APIs.
- Deterministic package/class/method/symbol naming and cross-module linking.
- Fiber/context skeleton and universal argument/result banks.
- Block-method ABI and dispatcher statuses.
- Method/class/constant-pool splitting and sharding.
- Verifier, disassembler, and lowered-IR diagnostics.
- Runtime-private closure base and immutable info/shape registration without CAF evaluation.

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

- No general thunk/PAP/exception/scheduler semantics.
- No direct-call optimization beyond a trivial proven leaf case.
- No invokedynamic, vector optimization, TH, FFI, or Cabal integration.
- No class-per-closure default.

## Protected surfaces

- JSTG v1 semantics/version.
- Goal 0001 stack/direct-call decisions.
- Classfile/JDK profile and dependency pins.
- No generated class initializer may evaluate Haskell code.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] Backend module with JVM IR, lowering pipeline, deterministic class layout, and bytecode emitter.
- [ ] Minimal runtime classes: profile manifest, info/shape table, fiber result banks, dispatcher, strict closure/value forms, launcher.
- [ ] Symbol/link manifest and duplicate/missing/profile mismatch diagnostics.
- [ ] Deterministic splitting/sharding pass with configurable conservative budgets.
- [ ] Verification pipeline using bytecode-library checks, classfile inspection, and `java -Xverify:all`.
- [ ] Lowered JVM IR/class dump and minimized failure bundle.
- [ ] Adversarial large-function/module/constant-pool corpus.

## Implementation sequence

1. Freeze JVM IR and block ABI against JSTG and Goal 0001 proof obligations.
2. Implement deterministic naming, module partitioning, symbol/link manifest, and runtime profile checks.
3. Implement strict primitive/local/control lowering to JVM IR.
4. Implement emitter and minimal loader/launcher.
5. Add stack-map/verifier checks before executing generated code.
6. Implement deterministic split/shard planning before emission, not as retry-after-failure.
7. Run adversarial size/identifier/link/profile cases and clean classloader cycles.
8. Perform fresh backend/verifier/security review.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Writer A: JVM IR/lowering/model with no bytecode-library leakage.
- Writer B: emitter/verifier/splitting after ABI freeze.
- Reviewer: read-only classfile/verifier/classloader/metaspace and deterministic naming audit.
- Governor owns ABI/profile/shared runtime interfaces.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

- [ ] Backend consumes only validated JSTG and rejects an unvalidated/feature-mismatched bundle.
- [ ] Generated classes are byte-identical across repeated clean builds for the same inputs/profile.
- [ ] Every emitted class passes selected library verification and `java -Xverify:all` before qualification.
- [ ] Adversarial oversized input is deterministically split/sharded without method/pool/table overflow.
- [ ] Cross-module symbols resolve deterministically; missing/duplicate/profile mismatch fails with precise diagnostics.
- [ ] No mutable Haskell CAF/evaluation state resides in `<clinit>`.
- [ ] JVM IR is testable independently of concrete bytecode-library objects.
- [ ] Classloader unload/soak smoke tests reveal no unbounded loader/static registry leak in the kernel.
- [ ] Generated-code execution is sandboxable and does not inherit credentials/network.
- [ ] No unresolved critical/high verifier, classloader, determinism, or ABI finding.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] JVM IR unit/golden tests.
- [ ] Classfile verifier and disassembly snapshots.
- [ ] Size/pool/splitting adversarial fixtures.
- [ ] Symbol/link/profile negatives.
- [ ] Repeated deterministic class/JAR hashes.
- [ ] Classloader lifecycle smoke.
- [ ] Sandbox/security negatives.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- Verifier correctness requires unsafe/private JVM APIs.
- Deterministic splitting cannot satisfy classfile limits.
- Runtime ABI depends on hidden Java stack semantics.
- JSTG lacks necessary lowering metadata; return to Goal 0003 through explicit revision.

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Freeze JVM IR/block/link ABI.
2. Add runtime/profile/symbol skeleton.
3. Add strict lowering and emitter.
4. Add verification/disassembly.
5. Add splitting/sharding and adversarial corpus.
6. Add classloader/sandbox tests.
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
