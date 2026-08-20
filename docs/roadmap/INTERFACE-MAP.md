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

## Reserved trees (Goal 0000 will create)

| Path | Role | Owner |
|---|---|---|
| `flake.nix`, `flake.lock` | Nix environment pins | coordinator |
| `.envrc` | `use flake` for direnv | coordinator |
| `nix/` | Derivations, GHC bootstrap, fetch helpers | Goal 0000 Nix slice |
| `sources/manifest.json` | Immutable source identities, hashes, licenses | coordinator |
| `profiles/initial-profile.json` | Named compatibility profile | coordinator |
| `oracle/src/` | Native GHC smoke programs | oracle / coordinator |
| `oracle/expected/` | Protected normalized outputs | coordinator |
| `oracle/protected/` | Hidden/protected cases | coordinator |
| `tests/foundation/` | Manifest, lease, sanitizer, runner tests | Goal 0000 runner/Nix slices |
| `scripts/run_agent.py` and helpers | Supervised subagent adapter | Goal 0000 runner slice |

## Reserved trees (later goals; do not populate in 0000)

| Path | First goal | Notes |
|---|---|---|
| `spikes/` | 0001 | Architecture falsification only |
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
