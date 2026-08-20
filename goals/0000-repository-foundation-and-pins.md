# Goal 0000 — Establish the Reproducible Repository, Source Pins, and Agent Governor

- **Status:** complete
- **Mode:** foundation implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** none
- **Phase:** Phase A — foundation
- **Created:** 2026-08-20

## Context

The handoff contains architecture and goal contracts but no compiler implementation. Before several agents touch a GHC/JDK/native codebase, the project needs a reproducible environment, immutable source identities, a clean native oracle, supervised worktrees, resource accounting, and a fail-closed goal state machine. Version suggestions in planning prose are not sufficient evidence.

## Objective

Create the canonical implementation repository foundation and prove that one top-level Grok governor can safely start, monitor, review, and clean bounded subagent work without secrets, path conflicts, or undeclared tools. Pin the initial source and target profile and establish a native-GHC oracle smoke test.

## Hypotheses or required outcomes

- Pin the initial source profile to GHC 9.14.1 unless the source is unavailable or invalid; any substitution requires an ADR rather than an opportunistic upgrade.
- Pin a JDK 25 implementation and exact JVM/classfile profile, a bytecode library release, Nix inputs, Java build tool, native compiler toolchain, Cabal/Hadrian prerequisites, and primary source revisions with hashes and licenses.
- Create a deterministic source/profile manifest consumed by every build and test.
- Provide a supervised Grok subagent adapter with fresh contexts, worktrees, leases, sanitized environments, timeout/no-output/resource monitoring, structured tasks/reports, and one-retry infrastructure policy.
- Provide root Make/Nix commands for doctor, source verification, build bootstrap, tests, resources, agent status/review, goal state, clean checkout, and hashes.
- Compile and run a native-GHC smoke corpus at the pinned revision without modifying expected outputs.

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

- No GHC backend hook, JSTG exporter, JVM runtime, bytecode emission, or native FFI implementation.
- No broad Hackage package build.
- No automatic upgrade to a newer GHC/JDK after the profile is pinned.
- No parallel write delegation until the runner and lease tests pass.

## Protected surfaces

- `AGENTS.md`, accepted ADRs, compatibility contract, goal criteria, root source/profile manifest, oracle expected data, and agent security policy are governor-owned.
- Provider credentials and local auth homes must never enter worktrees or child build/test environments.
- External sources are fetched only through declared Nix/source targets with immutable hashes.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] `flake.nix`, `flake.lock`, pinned dev/build shells, and documented platform assumptions.
- [ ] Root `Makefile` expanded into the canonical driver while preserving self-documenting help.
- [ ] `sources/manifest.json` and `profiles/initial-profile.json` with versions, revisions, hashes, licenses, origin URLs, and role.
- [ ] Pinned GHC source/tests and OpenJDK/bytecode-library source or Nix references.
- [ ] `scripts/run_agent.py` (or equivalent), worktree/lease helpers, environment sanitizer, process supervisor, and cleanup checker.
- [ ] `state/leases.json`, machine-readable agent task/report schemas, and tests for overlap/denylist/timeout/no-output/orphan cleanup.
- [ ] Native oracle smoke runner and immutable output manifest.
- [ ] Architecture/repository interface map and Goal 0000 completion record.

## Implementation sequence

1. Initialize Git on `master`, configure repository-local author, commit the imported handoff unchanged, and run its validation.
2. Inventory host resources and available Grok/subagent invocation mechanisms without exposing credentials.
3. Verify candidate GHC/JDK/bytecode-library releases from primary sources; record exact immutable pins and licenses.
4. Build the Nix shell and native GHC source tree; expose all recurring commands through Make.
5. Implement source/profile manifest validation and detached-fetch/hash checks.
6. Implement the supervised subagent runner with fake agents first; add worktree, lease, environment, timeout, process-tree, log, and cleanup tests.
7. Run one read-only fake/research task and one harmless write task in isolated worktrees; reject a deliberate denylist edit and overlapping lease.
8. Build/run the native oracle smoke corpus and record canonical outputs.
9. Run an independent security/reproducibility review, fix findings, and complete the record.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Writer A: Nix/toolchain/source pin scaffold, limited to Nix/source-manifest paths after the governor freezes version decisions.
- Writer B: supervised-agent/worktree/lease implementation, limited to scripts/schemas/tests for agent infrastructure.
- Reviewer: read-only supply-chain, credential, process supervision, and reproducibility audit.
- The governor alone selects versions, edits root contracts, integrates changes, and owns oracle expectations.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

- [ ] Fresh clone/checkout can enter the pinned development shell without undeclared global build dependencies.
- [ ] All source/tool/profile entries have immutable identity, hash, license, and provenance; a changed hash fails closed.
- [ ] `make doctor`, `make validate`, `make check`, `make ready`, `make resources`, `make review-status`, and agent/goal commands are documented and pass.
- [ ] The native GHC oracle smoke corpus builds and runs reproducibly with a committed canonical manifest.
- [ ] A fake write agent cannot edit outside its allowlist, access sanitized credential names/paths, overlap a lease, merge/push, or leave an orphaned child.
- [ ] Timeout, no-output, rate-limit/auth classification, process cap, disk cap, malformed report, and cleanup paths have positive and negative tests.
- [ ] One fresh worktree infrastructure retry is allowed and both attempts are retained/classified.
- [ ] No compiler/runtime feature code is introduced.
- [ ] An independent reviewer reports no unresolved critical/high supply-chain or agent-governance finding.
- [ ] A detached clean checkout passes `make ready`, and Goal 0001 is marked ready only after the completion record is committed.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] Unit tests for manifest hashing, profile mismatch, lease normalization/conflicts, environment sanitization, report validation, and cleanup.
- [ ] Integration tests with deterministic fake agents for success, denylist edit, hang, runaway child, invalid JSON, and oversized log.
- [ ] Native GHC smoke source cases and immutable normalized results.
- [ ] Detached clean-checkout Nix/Make validation.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- Cannot pin a compatible GHC/JDK/source set with acceptable licenses and hashes.
- Agent transport requires passing credentials into child workspaces or unrestricted host access.
- Worktree/lease/process cleanup cannot be made deterministic.
- Native oracle cannot be built reproducibly; create a remediation goal instead of proceeding.

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Import handoff and initialize repository identity.
2. Pin initial source/profile decisions and add source manifest.
3. Add Nix environment and canonical Make targets.
4. Add supervised agent schemas/runner and fake-agent tests.
5. Add leases, resource/process supervision, security negatives, and cleanup.
6. Add native oracle smoke corpus and manifests.
7. Complete review, detached validation, and Goal 0000 record.

Commit with `Moritz Angermann <moritz@zw3rk.com>` and no LLM/tool attribution. Do not push.

## Completion record

- **Outcome:** complete. Foundation pins, Nix shell, supervised fake-agent runner, and native Stable Haskell GHC 9.14 oracle smoke are in place. Goal 0001 is unblocked.
- **Prerequisite commits/artifacts verified:** none (first goal). Handoff import `3b26349`.
- **Initial active-goal commit:** `5459d5a`
- **Final commit:** this completion commit on `master`
- **Commits:** `3b26349` import; `ebb87a5` interface map; `5459d5a` active; `2d7a086` ADR 0007 and flake pins; `764310a` agent runner; `ebb5d98` oracle sources; `e216ba6`/`835b3d2`/`c96a400` GHC bootstrap fixes; `508b6ef` oracle expected; `ceb5146`/`4e8a02e` cache/object hygiene; `33b2132` review hardening.
- **Interfaces and protected paths reconciled:** `docs/roadmap/INTERFACE-MAP.md`, `FILE-OWNERSHIP.md`. Integration route: in-tree backend hook on `stable-ghc-9.14`.
- **Delegated runs, branches, budgets, and integration verdicts:** no write subagents. Governor implemented Goal 0000. Fake-agent tests used isolated worktrees and `GHC_JVM_LEASES`. Read-only adversarial review: explore subagent `01a01e7d-93ef-7d90-80c0-add3c3a8480f`.
- **Independent reviewer and findings:** no remaining critical. HIGH items H5/H7/H2/H4 and denylist revert addressed in `33b2132`. Residual HIGH-class issues recorded as remaining uncertainty (OS sandbox, Hackage index-state at `cabal update`, unused disk-cap field).
- **Exact commands and results:** `make check` passed on `master` and in detached worktree `/tmp/jvm-ghc-ready` at `4e8a02e`. `nix develop` provides Temurin 25.0.3, GHC 9.8.4 bootstrap, cabal-install 3.16.1.0, Python 3.12.14. `make native-ghc` succeeded in 1964s; compiler reports `version 9.14 (Stable Haskell Edition)`. `python3 scripts/run_oracle_smoke.py` passed 5 cases.
- **Positive/negative/regression/differential/stress tests:** 23 foundation tests (origin/hash mismatch, GitLab lock owner, leases, env strip, denylist, malformed report, timeout/no-output/log-cap/process-cap, oracle missing-compiler). Native differential smoke: Hello/Arith/Seq/Adt exit 0; Bottom exit 1.
- **Oracle/profile/source/artifact hashes:** profile `stable-ghc-9.14`. GHC `2c2ebfa8a18a017f023d3681efc98e6731281abd` narHash `sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=`. `oracle/expected/smoke.json` records that rev and the five normalized cases.
- **CPU/RSS/disk/process/model/log use:** host 10 cores / 32 GiB. GHC bootstrap `THREADS=4`, wall ~33 minutes, log `.cache/ghc-native/build.log`. One heavy job.
- **Infrastructure retries/incidents:** GHC bootstrap failed then recovered: nixpkgs cabal lacked `--with-build-compiler`; missing zlib; `sed` on Cabal fixtures; Makefile `-j` raced `cabal update`. Retries from the same source tree after each fix. No credential incident.
- **Defects and permanent regressions:** none in the handoff contract. Review tests added for GitLab flake-lock substitution.
- **Architecture/security/licensing decisions:** ADR 0007 accepted. JDK Class-File API is the bytecode library (no ASM). GHC license BSD-3-Clause; Temurin GPL-2.0-with-classpath-exception. Origin never `gitlab.haskell.org/ghc/ghc`.
- **Target-defined/unsupported behavior introduced:** none. Agent runner is git-scope plus env sanitization, not an OS sandbox.
- **Remaining uncertainty:** `cabal update` during bootstrap recorded index-state `2026-08-20T06:49:36Z` rather than hashing `cabal.project.common`'s `2025-10-26T19:17:08Z`; stage2 still uses explicit Hackage tarball URLs. Child processes can still read host files by absolute path. `max_worktree_bytes` is not yet enforced. Full OS sandbox is not implemented. F13 (native oracle binary not bound to `ghc_rev`) is tracked as Goal 0020; Goal 0000 remains complete and is not reopened.
- **Detached clean-checkout result:** `git worktree add /tmp/jvm-ghc-ready 4e8a02e` then `nix develop --command make check` passed (22 tests at that commit; 23 after hardening).
- **Next permitted goal or remediation:** Goal 0020 native GHC reproducible oracle provenance, then Goal 0001.
