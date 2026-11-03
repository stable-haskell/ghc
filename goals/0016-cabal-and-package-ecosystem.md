# Goal 0016 — Integrate Cabal and Qualify a Foundational Package Overlay

- **Status:** blocked
- **Mode:** toolchain and ecosystem implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0013, Goal 0014, Goal 0015
- **Phase:** Phase E — package ecosystem
- **Created:** 2026-08-20

## Context

Compiler/runtime success is not ecosystem success. Cabal stages, package databases, interfaces, TH, custom setup, C/C++, hsc2hs/c2hs/pkg-config, platform CPP, JAR/native linking, and foundational packages must work reproducibly without an unbounded undocumented fork.

## Objective

Implement a Cabal-facing compiler toolchain and versioned package overlay, then build and qualify a representative foundational package set with explicit unchanged/FFI/shim/platform/private-RTS classifications.

## Hypotheses or required outcomes

- Cabal compiler flavor/tool descriptors and package database/unit/link behavior.
- JSTG/class/native interface/recompilation artifacts.
- `hs-boot`, selected Backpack/mixins, TH stages, custom Setup policy.
- `hsc2hs`, `c2hs`, `pkg-config`, C/C++ source and native artifact integration.
- Versioned package overlay/status database and minimized patches.
- Foundational pure/FFI/OS/crypto/compression/network/process package qualification.
- Automated scanner for Cmm/foreign-prim/private RTS/GHC API surfaces.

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

- No claim that all Hackage builds.
- No silent Java rewrite when ordinary FFI packaging suffices.
- No unsupported private RTS code accepted through patches that remove semantics.
- No package performance tuning before correctness.

## Protected surfaces

- Package qualification criteria and expected results.
- Overlay classification schema.
- Source/version/license hashes.
- Compiler/profile manifests and release claim matrix.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] Cabal integration and documented compiler invocation/profile discovery.
- [ ] Package/interface database and deterministic incremental rebuild/link artifacts.
- [ ] Build-tool adapters for custom setup/TH/native sources/hsc2hs/c2hs/pkg-config.
- [ ] `packages/status.yaml` (or equivalent) with version, class, patches, native deps, tests, known issues, owner.
- [ ] Pinned package index/source set and license report.
- [ ] Foundational package overlay with minimized patches and upstream notes.
- [ ] Package build/test matrix and failure reproductions.
- [ ] Scanner/report for unsupported implementation surfaces.

## Implementation sequence

1. Freeze Cabal/compiler interface, target triple/CPP macros, package artifact layout, and overlay schema.
2. Build a pure multi-package project with package DB/recompilation tests.
3. Add TH/custom Setup staging under sandbox.
4. Add C/C++/hsc2hs/c2hs/pkg-config/native profile handling.
5. Scan the selected foundational set and classify before patching.
6. Port/package in bounded groups: pure core, bytes/text, compression, network/process/time, crypto representative set.
7. Minimize patches, distinguish target adaptation from semantic workaround, and record upstream candidates.
8. Run clean package matrix, incremental rebuild, security/license, and adversarial ecosystem review.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Writer A: Cabal/toolchain/package DB/artifact integration.
- Writer B: package scanner/status schema and one disjoint package group after interfaces freeze.
- Additional package groups run sequentially or at most two disjoint groups.
- Reviewer: read-only patch-semantic, build-script security, license, and classification audit.
- Governor owns overlay schema, qualification thresholds, and shared toolchain files.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

- [ ] Cabal can configure/build/test/install a pure multi-package project using the JVM compiler from clean Nix without hidden manual commands.
- [ ] Incremental/recompilation behavior is deterministic and invalidates correctly on JSTG/RTS/profile/interface changes.
- [ ] TH/custom Setup/native-source/hsc2hs/c2hs/pkg-config paths are explicit, sandboxed, and reproducible for supported cases.
- [ ] Every selected package is classified before modification; private RTS/Cmm/foreign-prim surfaces are reported precisely.
- [ ] At least 50 foundational/representative packages build and pass applicable tests, including pure, bytes/text, compression, network/process/time, and representative crypto/FFI categories where licenses/platforms permit.
- [ ] Every patch is minimal, version/profile-scoped, tested, licensed, and documented; no patch silently weakens semantics.
- [ ] Package/native sources are immutable and content-addressed; custom build scripts receive no secrets/network outside declared fetches.
- [ ] Failure matrix distinguishes compiler/runtime bug, package target port, unsupported boundary, and infrastructure issue.
- [ ] No unresolved critical/high Cabal staging, package DB, native build, security, license, or semantic-patch finding.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] Pure multi-package/package DB/recompilation.
- [ ] TH/custom Setup staging.
- [ ] hsc2hs/c2hs/pkg-config/native source.
- [ ] 50+ package build/test matrix.
- [ ] Unsupported scanner.
- [ ] Patch/license/source manifest.
- [ ] Incremental and detached clean build.
- [ ] Build-script sandbox/security negatives.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- Cabal requires unversioned hidden compiler state.
- Custom build/native paths cannot be sandboxed or reproduced.
- Foundational packages require widespread semantic weakening rather than target ports.
- License/source integrity cannot be established.

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Freeze Cabal/artifact/overlay contracts.
2. Add pure package toolchain/DB/linking.
3. Add TH/custom Setup staging.
4. Add native/hsc2hs/c2hs/pkg-config.
5. Add scanner/status/source/license manifest.
6. Qualify pure/bytes/text/compression groups.
7. Qualify network/process/time/crypto groups.
8. Matrix/review/completion record.

Commit with `Moritz Angermann <moritz@zw3rk.com>` and no LLM/tool attribution. Do not push.

## Completion record

- **Outcome:** partial implementation slices landed on master; goal status in state/goal-state.json is blocked pending full release qualification campaign; in-scope slices: multi-unit `UnitPaths`, 3-unit `ghc-pkg` DAG, recompilation invalidation, `hs-boot`, 60-package overlay `packages/status.json` (`ea23c7f7d`)
- **Prerequisite commits/artifacts verified:** `ea23c7f7d`; artifacts `packages/status.json` (60 packages), `scripts/package_surface_scanner.py`
- **Initial active-goal commit:** pending (status in state/goal-state.json is blocked)
- **Final commit:** pending (status in state/goal-state.json is blocked); Phase-26 reconciliation files uncommitted, commit owed after Fable review
- **Commits:** `ea23c7f7d` (Phase 24 multi-unit `UnitPaths`, 3-unit `ghc-pkg` DAG, recompilation invalidation, `hs-boot`, 60-package overlay `packages/status.json`)
- **Interfaces and protected paths reconciled:** 60-package overlay manifest; scanner classifications; no mutable upstream pins
- **Delegated runs, branches, budgets, and integration verdicts:** none; direct single-writer turn, no subagent branches
- **Independent reviewer and findings:** Fable review owed; working tree left ready and uncommitted
- **Exact commands and results:** `python3 scripts/generate_support_matrix.py --write` (no-op) + `--check` OK; `python3 scripts/build_release_manifest.py --write` + `--check` OK; `make support-matrix-check` (11 tests OK); `make release-manifest-check` (27 tests OK); `make goal-status-consistency-check` (12 tests OK); `python3 -m unittest tests.foundation.test_gate_covers_all_suites` (7 tests OK)
- **Positive/negative/regression/differential/stress tests:** release suite 27/27 OK; support-matrix suite 11/11 OK; overlay/scanner qualification at delivery commit
- **Oracle/profile/source/artifact hashes:** ghc-src rev `2c2ebfa8a18a017f023d3681efc98e6731281abd`; release root_tree_sha256 `80b1b0f87d0a52f7d4fba67e2942b2cd21ca74bb2bcd14551c94156e57400087`; support-matrix + ledger bindings recomputed live
- **CPU/RSS/disk/process/model/log use:** no heavyweight job; targeted python/unittest and leaf make targets only
- **Infrastructure retries/incidents:** none
- **Defects and permanent regressions:** 48/48 D-001..D-048 checklist items marked [x] in DEFECTS.md (historical narrative notes marked SUPERSEDED); no new defects in this turn
- **Architecture/security/licensing decisions:** Apache-2.0 SPDX headers retained; credential scan clean; no new FFI/native surface
- **Target-defined/unsupported behavior introduced:** none; `unsupported-private-rts` set enumerated in the overlay, scanner-enforced
- **Remaining uncertainty:** overlay growth beyond the 60-package baseline stays scheduled
- **Detached clean-checkout result:** deferred: tree retained uncommitted for Fable review; rerun at commit time
- **Next permitted goal or remediation:** 0017 qualification consumes the pinned 60-package overlay
