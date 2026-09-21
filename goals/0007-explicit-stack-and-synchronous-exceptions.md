# Goal 0007 — Productionize the Explicit Stack and Synchronous Exception Semantics

- **Status:** complete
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

> **Evidence owed (D1 / 2026-09-22):** Exception delivery and stack-frame behaviour under Goal 0023 ownership + one-lock must be re-proven where 0023 changes interleaving. Differential evidence for exception primops is owed to Goal 0024. Prior signing remains historically complete.
>
> **Evidence provided by W1.10 (2026-09-23):** compiled-Haskell exception differential through the real pipeline (`--check-jvm` 8/8; four observing shapes × `-O0`/`-O1`) at integrate tip after X10R3-A `2852d20a059a8b9bb19224bbc8f9758b435cae61` (master integrate names that tip; verdict `coord/verdicts/W1.10-c66df5c0.md`). Goal 0007's compiled-Haskell exception evidence debt is substantially paid by W1.10.

**Status: complete.** Nine of nine criteria met at the signing pin `5d139ba4`
(tree `7e1f8d2217aa5d8a8c67d634886820b53fdbcd72`). Authoritative evidence is
`oracle/0007/AC-STATUS.md`. The green gate is
`oracle/0007/evidence/2026-09-19-completion-gate/make-ready.log`
(`GATE_DONE exit=0`, ends `ready: scaffold gates and spike gates passed`).

- **Outcome:** nine of nine criteria met. Segmented stacks spill through
  `UnderflowFrame`, synchronous `RAISE` unwinds every frame kind, logical
  `stackOverflow` is catchable from `reserve`, and the 80-program differential
  corpus matches native stdout at `-O0` and `-O1`, as cited in
  `oracle/0007/AC-STATUS.md`.
- **Prerequisite commits/artifacts verified:** Goal 0006 complete at
  `184075da` (`oracle/0006/AC-STATUS.md`). Reconciliation evidence:
  `oracle/0007/evidence/2026-09-19-reconciliation-gate/`.
- **Initial active-goal commit:** `12eeb84d` "Activate Goal 0007."
- **Final commit:** the commit carrying this record. Signing pin: `5d139ba4`.
- **Commits:** `12eeb84d` through `5d139ba4`.
- **Interfaces and protected paths reconciled:**
  `docs/architecture/GOAL-0007-INTERFACE-MAP.md`,
  `docs/testing/GOAL-0007-FREEZE.md`. Acceptance criteria section
  byte-identical to activation (sha256 prefix `a44221554f79fea4`, heading
  included).
- **Delegated runs, branches, budgets, and integration verdicts:** stack and
  corpus slices integrated onto `master` after worktree gates. No push.
- **Independent reviewer and findings:** adversarial review of the pre-repair
  tip found CRITICAL codegen `FAULT` on failed `reserve` (must `RAISE`), plus
  catch/`raised` and uncaught-summary gaps. Repairs in `9e02ec9b` /
  `5d139ba4`. Tag `review-1334` remains current; ready log reports review not
  due (11 commits since).
- **Exact commands and results:** `make ready` inside `nix develop --offline`
  (non-login shell) at `5d139ba4`: spikes, `make check` (including
  `goal0007-tests`: 80 programs, `Ran 2 tests in 105.678s`, OK;
  `goal0006-tests` OK; e2e SelfCheck 55 lines), review-status, resources.
  Log cited above.
- **Positive/negative/regression/differential/stress tests:** SelfCheck 55
  lines including RAISE-through-underflow and AC3 limit-bypass control;
  `tests/goal0007/test_corpus_differential.py`; Goal 0005/0006 suites green
  in the same `make check`.
- **Oracle/profile/source/artifact hashes:** handoff `MANIFEST.json` /
  `SHA256SUMS` at the signing pin.
- **CPU/RSS/disk/process/model/log use:** ready log records 32.0 GiB physical,
  508.9 GiB filesystem free at the end of the gate. One heavy job at a time.
- **Infrastructure retries/incidents:** earlier ready attempts on pre-repair
  tips (ready3–ready5) are superseded by this signing-pin gate after the
  RAISE/codegen repair. Non-login `bash -c` used throughout to keep the FFI
  clang path inside the Nix shell.
- **Defects and permanent regressions:** none left open as CRITICAL or HIGH.
- **Architecture/security/licensing decisions:** no new ADR; no new dependency.
  Haskell exceptions remain `HsException`, not `Throwable`.
- **Target-defined/unsupported behavior introduced:** catch/raise are RTS-only
  in this goal (no Haskell `catch` in the differential corpus). Oversized
  single `reserve` may grow one segment past `INITIAL_STACK` while still
  respecting the profile limit.
- **Remaining uncertainty:** asynchronous delivery and three-state masking are
  Goal 0008. Multi-capability scheduling and synchronous `throwTo` rendezvous
  are Goal 0009.
- **Detached clean-checkout result:** not re-run; the signing-pin `make ready`
  was on this working tree at `5d139ba4` with a clean index for tracked paths.
- **Next permitted goal or remediation:** Goal 0008, status `ready`.
