# Goal 0001 — Falsify the Critical Stack, Reachability, FFI, and Bytecode Assumptions

- **Status:** ready
- **Mode:** research implementation and hard gate
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0000
- **Phase:** Phase A — architecture falsification
- **Created:** 2026-08-20

## Context

The integrated architecture deliberately chooses JVM object storage plus an RTS semantic-reachability pass, an explicit Haskell stack with bounded Java-call acceleration, standard FFM for ordinary native calls, and deterministic classfile splitting. These are hypotheses at the most contested joints. Building the general compiler first would bury architectural failure under large sunk cost.

## Objective

Build small executable prototypes and native-GHC differential experiments that either validate the baseline enough to proceed or falsify it with precise evidence. Freeze the resulting ADR set before Goals 0002–0004.

## Hypotheses or required outcomes

- Demonstrate or falsify cyclic/chained ephemeron semantics over host-object storage with administrative roots and a semantic trace.
- Demonstrate or falsify blocked-indefinitely detection when blocked continuations strongly retain their resources, including mutual cycles.
- Demonstrate the semantic-safe-point invariant with all unique Haskell liveness explicit and no Java-frame capture.
- Demonstrate async interruption during thunk evaluation, black-hole recovery, and `noDuplicate#`-protected observable effects.
- Demonstrate bounded direct-call acceleration that always bounces before host overflow and before semantic inspection/delivery.
- Demonstrate FFM downcall/upcall/native-thread callback, pinned memory, root/lifetime registration, and negative lifetime behavior.
- Demonstrate verifier-safe deterministic splitting for oversized methods/constant pools/classes.
- Measure host-object access/allocation against a minimal handle/slab prototype only enough to inform fallback tradeoffs; do not build a production collector.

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

- No production GHC adapter, JSTG v1, general code generator, scheduler, collector, or boot libraries.
- No performance claim for the eventual compiler.
- No fallback architecture selected before all mandatory experiments and review.
- No weak-reference-only implementation accepted as proof of ephemeron behavior.

## Protected surfaces

- Native-GHC oracle programs/expected observations and experiment thresholds are governor/oracle-owned.
- Accepted ADRs are changed only after experiment artifacts are frozen.
- Spikes may not introduce dependencies into production modules.
- No `Unsafe`, JNI, private JVM APIs, `Thread.stop`, or host stack introspection.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] `spikes/reachability/` host-object semantic tracer and independent graph reference model.
- [ ] `spikes/stack/` explicit frames, thunk/update/black-hole state, direct-call fuel, async injection at bounce, and native-GHC comparison cases.
- [ ] `spikes/ffi/` controlled native library and FFM downcall/upcall/callback/lifetime tests.
- [ ] `spikes/classfile/` adversarial generator, splitter, verifier runner, and deterministic outputs.
- [ ] `spikes/storage/` bounded host-object versus minimal handle/slab micro-prototype with raw measurements and no production recommendation by benchmark alone.
- [ ] Architecture decision matrix, artifact hashes, raw/normalized results, and accepted/superseding ADRs.
- [ ] A machine-readable continuation verdict for each later architecture dependency.

## Implementation sequence

1. Freeze experiment questions, inputs, expected semantic outcomes, resource limits, and decision criteria before implementation.
2. Use separate file-disjoint worktrees for reachability and stack spikes; serialize heavy runs.
3. Create native-GHC oracle programs for weak/finalizer/deadlock/noDuplicate/async behavior and preserve exact toolchain flags.
4. Implement the smallest controlled object graph and semantic tracer; test fixed-point activation/clearing and admin-root exclusion.
5. Implement explicit stack/frames and a synthetic thunk evaluator; deliver async requests only at bounce and test every state transition.
6. Implement FFM fixtures and callback/root protocol under the pinned JDK/native toolchain.
7. Implement classfile stress generator/splitter and run library verifier plus `java -Xverify:all`.
8. Run bounded storage microbenchmarks after correctness artifacts are frozen.
9. Have independent reviewers attack each result; reconcile facts versus inferences and accept/supersede ADRs.
10. Emit a pass/fail continuation manifest. Leave dependent goals blocked on any failed critical joint.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Writer A: reachability/deadlock prototype only.
- Writer B: explicit stack/async/direct-call prototype only.
- Writer C, scheduled after one writer finishes: FFM/classfile spike or split into sequential leases.
- Oracle/reviewer: read-only native-GHC cases and adversarial review; cannot edit spike implementations during evaluation.
- Governor owns criteria, decisions, ADRs, and final verdict.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

- [ ] All mandatory cases in `REACHABILITY-AND-GC.md` have executable outcomes and independent reference/native comparisons where applicable.
- [ ] Cyclic key↔value and chained ephemeron cases either match the selected profile or produce a formal failed-gate record; leaks are not reported as success.
- [ ] Blocked-fiber self-retention and two-resource cycles are classified correctly without destroying continuations needed for exception delivery.
- [ ] At every semantic trace/async point, runtime assertions prove all live Haskell references are in explicit roots; deliberate hidden-local cases are rejected.
- [ ] Async interruption/noDuplicate cases do not replay the protected observable effect relative to the oracle.
- [ ] Direct-call stress reaches arbitrary source recursion without JVM `StackOverflowError` and bounces within the declared fuel bound.
- [ ] FFM tests pass for downcalls, upcalls, foreign-thread callbacks, ownership, close, and negative use-after-close/callback-after-close cases.
- [ ] Adversarial generated classfiles split deterministically and pass all selected verifiers without crossing configured class/method/pool limits.
- [ ] Raw performance measurements and host configuration are recorded without turning prototype speed into a semantic waiver.
- [ ] Each baseline ADR is accepted, amended, or superseded with evidence; no critical/high review finding remains unresolved.
- [ ] Goals 0002–0004 become ready only for the architecture explicitly authorized by the continuation manifest.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] Native-GHC weak/finalizer/deadlock/noDuplicate/async oracle corpus.
- [ ] Independent bounded graph model and randomized seeded reachability graphs.
- [ ] Explicit-stack state-machine tests with exception injection at every transition.
- [ ] Direct-call depth/fuel and hidden-live-local negative tests.
- [ ] FFM ABI/lifetime/native-thread callback matrix.
- [ ] Classfile size/pool/frame/fuzz fixtures and deterministic hash comparison.
- [ ] Bounded JMH or equivalent raw microbenchmarks with no performance gate except catastrophic structural evidence.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- Exact semantic roots cannot be enumerated under controlled closure escape.
- HRP cannot express mandatory ephemeron/deadlock cases.
- Async correctness requires inspecting/capturing Java frames.
- Standard FFM cannot support required ordinary ABI/lifetime/callback behavior without unsafe private APIs.
- Classfile splitting cannot preserve verifier/control-flow correctness.
- On failure, create a remediation/alternative-architecture goal and keep dependent work blocked.

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Freeze experiment contract, oracle manifest, and thresholds.
2. Add reachability reference model and host-object prototype.
3. Add explicit stack/async/direct-call prototype.
4. Add FFM prototype and controlled native fixtures.
5. Add classfile splitter/verifier prototype.
6. Add bounded storage measurements.
7. Integrate adversarial reviews and accepted/superseding ADRs.
8. Commit continuation manifest and completion record.

Commit with `Moritz Angermann <moritz@zw3rk.com>` and no LLM/tool attribution. Do not push.

## Completion record

- **Outcome:** pending
- **Prerequisite commits/artifacts verified:** Goal 0000 `completion_commit` `244aa76802020e7fbbd512f602fc2c9eb187a93d`; `artifact_manifest` `sources/manifest.json` (source pins only; SHA-256 `199551855c1383aef0db67cbaee991e40588a879a9ad8149e3f1d1a2416bac85`). Native oracle binary is **not** bound to `ghc_rev` (F13).
- **Initial active-goal commit:** pending
- **Final commit:** pending
- **Commits:** pending
- **Interfaces and protected paths reconciled:** pending
- **Delegated runs, branches, budgets, and integration verdicts:** pending
- **Independent reviewer and findings:** read-only run `0001-adv-review-99729b4` of `99729b4`; report SHA-256 `00a77e43ee4365db902441295938698a9931cd7bafb677aeb5e3488a52dd2541`. HIGH F1–F4 accepted and repaired in the freeze revision that follows that evidence commit (`deRefWeak` HRP-002 probe, exception-retry STACK-006 probe, `--write-expected` gate, protected `oracle/0001/src/` and `oracle/0001/evidence/`). Goal remains unactivated.
- **Exact commands and results:** pending
- **Positive/negative/regression/differential/stress tests:** pending
- **Oracle/profile/source/artifact hashes:** pending
- **CPU/RSS/disk/process/model/log use:** pending
- **Infrastructure retries/incidents:** pending
- **Defects and permanent regressions:** pending
- **Architecture/security/licensing decisions:** pending
- **Target-defined/unsupported behavior introduced:** pending
- **Remaining uncertainty:** F13: native GHC `--info` `Project Git commit id` is `GIT_COMMIT_ID`; binary SHA-256 `f7e764dcba6aa2893c11fa71087bbba4dd83001edeb31abec4bd320f8af4641d` is a host snapshot, not a pin. Bootstrap used live Cabal/Hackage fetches. Trusted `oracle/expected/0001/` capture and Goal 0001 activation remain blocked. Evidence: `oracle/0001/evidence/2026-08-20T110000Z-native-ghc-provenance-f13/`.
- **Detached clean-checkout result:** pending
- **Next permitted goal or remediation:** pending
