<!-- SPDX-License-Identifier: Apache-2.0 -->
# Repository interface and path map

Recorded before Goal 0000 implementation edits. This is an inventory of
existing surfaces, reserved trees, and owners. It is not a claim that the
compiler already exists.

## Existing trees (handoff)

| Path | Role | Owner |
|---|---|---|
| `AGENTS.md` | Binding repository instructions and invariants | coordinator |
| `GROK_HANDOFF.md` | Governor execution contract | coordinator |
| `README.md` | Entry point and goal graph | coordinator |
| `LICENSE` | Apache-2.0 | coordinator |
| `Makefile` | Canonical driver | coordinator after Goal 0000 |
| `MANIFEST.json`, `SHA256SUMS` | Handoff file hashes | coordinator |
| `docs/adr/` | Accepted architectural decisions | coordinator |
| `docs/architecture/` | Invariants, JSTG, RTS, reachability, compatibility | coordinator |
| `docs/operations/` | Agents, resources, security, review | coordinator |
| `docs/research/SOURCE-REGISTER.md` | Primary-source classes to pin | coordinator |
| `docs/roadmap/` | Phase gates, ownership, this map | coordinator |
| `docs/testing/` | Oracle policy, conformance, Goal 0001 matrix | coordinator / oracle |
| `goals/` | Goal contracts and completion records | coordinator |
| `goal-prompts/` | Execution prompts; `ORCHESTRATOR.goal` is coordinator-only | coordinator |
| `inputs/` | Frozen source review and baseline; never rewritten | coordinator |
| `schemas/` | Goal/lease/task/report JSON Schema | coordinator |
| `scripts/` | Doctor, validate, hashes, goal-next, resources, review-status | coordinator; later leased for agent runner |
| `state/goal-state.json` | Goal DAG and status | coordinator |
| `state/leases.json` | Path leases | coordinator / runner |

## Existing trees added by Goal 0000

| Path | Role | Owner |
|---|---|---|
| `flake.nix`, `flake.lock` | Nix environment pins | coordinator |
| `.envrc` | `use flake` for direnv | coordinator |
| `sources/manifest.json` | Immutable source identities, hashes, licenses | coordinator |
| `artifacts/native-ghc/` | Reproducible native GHC oracle binary bind (Goal 0020) | coordinator |
| `artifacts/cabal-install-317/` | Offline cabal-install 3.17.0.1 tool bind (Goal 0020 gate) | coordinator |
| `nix/` | Offline native GHC derivation and hashed Hackage tarballs | coordinator |
| `profiles/initial-profile.json` | Named compatibility profile | coordinator |
| `oracle/src/` | Native GHC smoke programs | oracle / coordinator |
| `oracle/expected/` | Protected normalized outputs | coordinator |
| `tests/foundation/` | Manifest, lease, sanitizer, runner tests | coordinator |
| `scripts/run_agent.py` and helpers | Supervised subagent adapter | coordinator |
| `docs/adr/0007-stable-haskell-ghc-9.14-origin.md` | Source-origin decision | coordinator |

## Goal 0001 ownership (frozen before spikes)

| Path | Role | Owner / lease |
|---|---|---|
| `oracle/0001/contract.json` | Frozen experiment contract | coordinator |
| `docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md` | Human contract | coordinator |
| `docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md` | Case categories | coordinator |
| `oracle/0001/src/` | Native GHC 0001 oracle sources | oracle / coordinator |
| `oracle/0001/evidence/` | Invalid/contaminated captures; not expected results | coordinator |
| `oracle/expected/0001/` | Protected native 0001 outputs (empty until a committed freeze plus a later trusted capture) | coordinator |
| `spikes/reachability/` | Host-object HRP + graph model | Writer A only |
| `spikes/stack/` | Explicit stack / async / fuel | Writer B only |
| `spikes/ffi/` | FFM downcall/upcall/lifetime | Writer C sequential |
| `spikes/classfile/` | Splitter / verifier | Writer C sequential |
| `spikes/storage/` | Host vs slab measurements | after correctness; sequential |
| `spikes/continuation-verdict.json` | Joint PASS/FAIL manifest | coordinator after review |

Writer A and Writer B are file-disjoint. Writer C starts after one of A/B finishes. Heavy JVM/native jobs remain one-at-a-time.

## Reserved trees (later goals; empty in 0001)

| Path | First goal | Notes |
|---|---|---|
| `patches/ghc/` | 0002 | Overlay on pinned `stable-ghc-9.14` |
| `jstg/` | 0003 | Canonical JSTG model/validator |
| `backend/` | 0004 | JVM bytecode kernel |
| `runtime/` | 0005+ | JVM-hosted RTS |
| `boot/` | 0013 | Boot-library overlay |

## Disposable / never commit

| Path | Role |
|---|---|
| `.git/` | Repository metadata |
| `.worktrees/` | Isolated agent worktrees |
| `.agent-runs/` | Task/report/log evidence roots; retain metadata, not secrets |
| `.direnv/`, `.cache/`, `result`, `result-*` | Local Nix/direnv |
| `*.class`, `*.jar`, `*.hprof`, `*.jfr`, `*.log` | Build/runtime products |

## Frozen interfaces for Goal 0001

- Falsification matrix and experiment contract (seeds, thresholds, required observations, decision rule)
- Goal 0000 source/profile pins
- `oracle/expected/` including `oracle/expected/0001/`
- Accepted ADRs 0001–0008. Goal 0001 DISCHARGED the deferred outcomes on 2026-09-05:
  ADR 0002, 0004 and 0005 are ACCEPTED WITH BOUNDS and ADR 0003 is CONFIRMED WITH
  BOUNDS (it was `provisional; Goal 0001 must confirm or supersede`). Each carries a
  disposition section naming what Goal 0001 confirmed AND what it did not — notably
  that ADR 0003's host-collector interaction is UNTESTED, because HRP-007/008 are
  vacuous under the WeakReference prohibition. ADR 0008 (Clojure STM prior art) is
  accepted for the transactional layer and explicitly NOT for the
  reachability-integrated blocking half.
- No `Unsafe`, JNI, private JVM APIs, `Thread.stop`, or Java-stack semantics in spikes

## Frozen interfaces for Goal 0000

- Goal 0000 acceptance criteria in `goals/0000-repository-foundation-and-pins.md`
- Invariants in `AGENTS.md` and `docs/architecture/INVARIANTS.md`
- Accepted ADRs 0001–0006; ADR 0007 (Stable Haskell origin) is a coordinator-owned addition
- `inputs/01-source-cross-review.md` verbatim
- JSON Schema documents under `schemas/` (additive tests only unless a separate schema commit is reviewed)
- Oracle expected outputs, once committed

## Integration route (recorded, implemented in Goal 0002)

In-tree GHC backend hook after unarisation on `github:stable-haskell/ghc` (`stable-ghc-9.14`). This repository owns JSTG tools, JVM RTS, tests, Nix, and the governor. GHC-specific adapter code may live as patches applied to the pinned source. The general backend must not import GHC internals.

## Host snapshot at map time

- OS: macOS aarch64-darwin, 10 logical cores, 32 GiB RAM
- Nix 2.35.2 with flakes; no host JDK or GHC
- Default heavy jobs: 1; default `-j` cap: 4
- Canonical branch: `master`
