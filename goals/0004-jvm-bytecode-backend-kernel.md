# Goal 0004 — Build the Verifier-Safe JVM Backend Kernel

- **Status:** complete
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

- **Outcome:** **COMPLETE — all ten acceptance criteria settled**: AC3, AC6,
  AC7 PASS; AC1, AC2, AC4, AC5, AC8, AC9, AC10 PASS-WITH-BOUND, each bound
  stated on its row in `oracle/0004/AC-STATUS.md`, which is authoritative over
  this record where they differ. **Completion of this goal is not completion of
  the repository** — see *Remaining uncertainty*.
- **Prerequisite commits/artifacts verified:** Goal 0001 and Goal 0003 complete
  in `state/goal-state.json`. Goal 0003 closed with three PARTIALs, each by
  explicit invalidating revision, at a 16/17 gate stated honestly rather than
  re-rolled.
- **Initial active-goal commit:** `d6b6c01d` "Activate Goal 0004 in a dedicated
  commit"
- **Final commit:** the commit carrying this record
- **Commits:** 145 on `master` from `d6b6c01d` through this commit
- **Interfaces and protected paths reconciled:**
  `docs/architecture/GOAL-0004-INTERFACE-MAP.md`,
  `GOAL-0004-NAMING-AND-LINK-MANIFEST.md`, `GOAL-0004-LAYOUT-DECISIONS.md`;
  IR/block ABI frozen in `GOAL-0004-JVM-IR-AND-BLOCK-ABI.md`. No change under
  `oracle/expected/`, `oracle/protected/`, `docs/adr/`, `docs/spec/` or
  `docs/policy/`. One normative pin moved — `docs/testing/GOAL-0004-FREEZE.md`,
  `37d9578e210f600f` -> `161deb648ab6762c` — under Invalidating revision 1, with
  the pin updated in the same change and the guard verified still red on
  mutation.
- **Delegated runs, branches, budgets, and integration verdicts:** 29 branches
  under `agent/0004-*`. Every one integrated by governor re-run in the main
  checkout, never on a delegate's report. Two writers plus one read-only
  reviewer, one heavy build at a time, per
  `docs/operations/RESOURCE-BUDGETS.md`.
- **Independent reviewer and findings:** Five early rounds without a stopping
  rule; the rule was then fixed in `GOAL-0004-FREEZE.md` §5 and binds from the
  sixth. Two independent axes — JVM (classfile/verifier/classloader/naming) and
  security (trust boundaries) — returned five HIGHs between them that neither
  axis alone would have found. The 50-commit review gate, run at 108 commits,
  found two further HIGHs in shipping code. Rounds A (`b75026b2`, pin
  `9e292253`) and B (`1ff866e5`, pin `8b591a81`), both Fable 5.1, each returned
  no HIGH over every source commit since the previous round including its
  repairs, satisfying §5 clause 1 two of two. A final coverage-slice round at
  pin `3b619904` returned three record defects and no code defect; all three are
  repaired at `6fcd2372` and `c3be2779`.
- **Exact commands and results:** `make check-report` 18/18 passed, 0 failed;
  `make ready` rc=0 (`scaffold gates and spike gates passed`), fourteen spike
  verdicts `JVM-001..006` and `DEAD-001..008` all PASS. Exit codes captured into
  `.exit` files without a pipeline; logs and both exit files retained at
  `oracle/0004/evidence/2026-09-10-check-report/`. Run from the MAIN tree.
  `AGENTS.md:31`'s owed gate rerun after the metadata-only history correction is
  discharged by that same run.
- **Positive/negative/regression/differential/stress tests:** 2089 test
  executions across the modules `make ready` runs. Every repair in this goal
  carries a failing-first negative control demonstrated red before the fix and
  green after, with an adjacent positive control so the suite cannot pass by
  refusing everything. Determinism at N=20 with a two-site mutation control
  giving 10 variations in 20; classloader soak at N=20 generations with a
  planted-leak control holding all 20; sandbox at 25 tests with a 13-rule
  deny-default profile in which every allow is load-bearing by drop-one.
- **Oracle/profile/source/artifact hashes:** `MANIFEST.json` and `SHA256SUMS`
  regenerated and committed with every change; `make hashes` leaves the tree
  clean at this commit.
- **CPU/RSS/disk/process/model/log use:** 32 GiB host, 10 CPUs. Before each gate
  run: 58-63% physical memory used against a 70% soft incident, **0 KiB/s
  marginal paging** measured over a 5s window. One heavy job at a time. A
  200.9k-token session incident was recorded and that session was bounded to
  records and handoff.
- **Infrastructure retries/incidents:** **The one-retry-per-slice hard cap was
  breached and is recorded, not waived**, at
  `evidence/2026-09-08-retry-budget-breach/`. A resource hold was imposed at
  load 308 and ~15 MiB free, and was later shown to have rested on an 84% swap
  figure that is 30-day accumulated residue — a cumulative counter read as a
  rate. That misreading, not the hardware, is what kept the gate unrun for two
  days.
- **Defects and permanent regressions:** Six of this goal's defects were
  introduced by repairs, and two rounds found defects inside fixes for that
  round's own earlier findings; the count is kept at *Repair-introduced defects,
  counted* in `AC-STATUS.md`. No permanent regression is known. Eleven commits
  were corrected by `git filter-branch` to remove forbidden `Claude-Session:`
  trailers under the standing authorization at `AGENTS.md:31`, verified to
  preserve every tree byte-identically, with the author and dates unchanged.
- **Architecture/security/licensing decisions:** ADR 0009's corpus-bounded scope
  governs AC1 and AC3. `Emit` builds with `ClassFile.of()` and verifies before
  writing, exiting 2 — a verifier-rejected class cannot be shipped by
  construction. Invalidating revision 1 to `GOAL-0004-FREEZE.md` scoped §5
  clause 1 to source commits; it changes no verdict, and the arithmetic proving
  that is stated in the revision itself. Apache-2.0 throughout.
- **Target-defined/unsupported behavior introduced:** Terminating scrutinees and
  value-position branching are **refused with a typed diagnostic**, not lowered.
  Case tags equal by value are refused. Every refusal names a rule. No silent
  discard of source was introduced.
- **Remaining uncertainty:** **This goal is complete; the repository is not.**
  Seven repository-wide HIGHs are open — R01, R02, R03, R08
  (`scripts/run_agent.py`, `agent_env.py`, `agent_supervisor.py`), R04
  (`scripts/build_native_ghc.sh`), R05 (`spikes/deadlock/`), R15
  (`spikes/stack/`) — every one in a completed goal's territory, owned by no
  active goal, and each blocking **Goal 0005's** reconciliation gate rather than
  any criterion here. `goals/0021-stranded-defect-repair.md` is proposed to own
  them and awaits operator activation. The `tests/provenance` mode-1 failure is
  **OPEN** with its mechanism established but no fix; the green gate above is
  one draw at a rate where green is the majority outcome, and 0 failures in 39
  draws bounds that rate at ~3/39 and establishes nothing about zero. Every AC
  bound is the union of stated coverage, never a claim of absence.
