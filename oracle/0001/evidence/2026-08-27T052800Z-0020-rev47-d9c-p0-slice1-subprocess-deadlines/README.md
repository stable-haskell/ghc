# D9c P0 slice 1: bounded observer and preflight subprocess deadlines (052800Z)

Bounded remediation slice from parent integration commit `a21f049d2af0a46f14cabe04c805e195742e46ee` (Goal 0020 denied probe clearance record). Restores frozen v2 design contract at `113500Z`, adds contract schema v3 (`061000Z` label) with `supervision_deadlines` / `supervision_enforcement`, shared monotonic subprocess budgets for observer `ps` polling and execution preflight, and focused regressions.

**Directory labels `052800Z` and `061000Z` are opaque evidence identifiers, not UTC timestamps.**

## Scope

| Artifact | Role |
|---|---|
| `113500Z/.../probe-contract.json` (design) | Frozen `schema_version: 2` (`69ec5809…`) |
| `061000Z/.../probe-contract.json` (label) | `schema_version: 3`, `supervision_deadlines` block |
| `scripts/d9c_subprocess_budget.py` | kqueue anchor, bounded executor, slot-centric autonomous reaper |
| `scripts/d9c_probe_execution_preflight.py` | Preflight hooks with per-operation deadline checks |
| `tests/provenance/test_d9c_p0_slice1_subprocess_deadlines.py` | 142 focused regressions |

## Green evidence (sixteenth clearance)

| | Value |
|---|---|
| Focused | **142/142 OK** (`PYTHONWARNINGS=error::ResourceWarning` + module `unraisablehook` gate) |
| Broader | `make d9c-attribution-probe-check` → **329/329 OK** (187 + 142) |
| `make ready` | passed with **600s** wall cap |
| Reviewed-path digest | `87c0dfbb04f81f17fada35991aceb1b068d90e443d77884ca612a87caa1c89bc` |
| Frozen v2 hash | `69ec5809e433a18e596506caaeeefa5a9c8b6204b175c5890c114a3ecced04d7` |
| v3 `execution_gate.required_execution_evidence_id` | `2026-08-27T061000Z-0020-rev47-d9c-live-attribution-probe-execution-v3` |

## Adversarial review

**Sixteenth review cleared** this slice for commit. No P0/P1 blocker remains in the reviewed slice. **commit_permitted true**; **live_probe_permitted false**. **P0-01 administratively open until integration.**

Live probe remains blocked by **P0-02**, **P0-03**, **105/75/180 supervision/teardown evidence**, **D9C-IMPL-P1-06**, and **new immutable execution clearance**.

## Hard false

live probe / nix build / P0-01 closed / P0-02 fixed / P0-03 fixed / push
