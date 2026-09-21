# File ownership and protected surfaces

The path inventory is in [`INTERFACE-MAP.md`](./INTERFACE-MAP.md). This file is the ownership policy.

## Coordinator-only by default

- `AGENTS.md`
- `GROK_HANDOFF.md`
- `goals/` acceptance criteria and completion status
- `goal-prompts/ORCHESTRATOR.goal`
- accepted `docs/adr/`
- `docs/architecture/COMPATIBILITY-CONTRACT.md`
- root `flake.nix`, `flake.lock`, `Makefile` after Goal 0000 unless explicitly leased
- `sources/manifest.json`, `profiles/initial-profile.json`, `artifacts/native-ghc/`, `artifacts/cabal-install-317/`
- JSTG major/minor version declarations
- RTS ABI version declarations
- `oracle/expected/`, `oracle/protected/`, `oracle/0001/contract.json`, `oracle/0001/src/`, `oracle/0001/evidence/`, qualification thresholds and normalizers
- `oracle/0010/model/` — Goal 0023 / W1.1 wait/wake reference model (INV-TEST-001; also in `scripts/agent_leases.py` `PROTECTED_PREFIXES`; digest guard in `tests/foundation/test_wait_wake_model_protected.py`)
- `docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md`, `docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md`
- `state/goal-state.json`, `state/leases.json`
- release/signing/publishing configuration

## Safe delegation examples

- isolated validator node/fixture implementation;
- generated primop mapping rows with fixed schema;
- mechanically specified bytecode emitter instructions;
- disjoint runtime object/state-machine implementation after interfaces freeze;
- public test corpus additions;
- package classification/port in a dedicated package directory;
- documentation generated from accepted code/schema;
- read-only source mapping and adversarial reviews.

## Conflict rule

If a subagent must change a coordinator-owned interface, it submits a proposal/report and failing test. The governor makes the interface change in a separate commit, rebases/recreates the slice from that commit, and only then resumes implementation. Agents do not race on shared contracts.
