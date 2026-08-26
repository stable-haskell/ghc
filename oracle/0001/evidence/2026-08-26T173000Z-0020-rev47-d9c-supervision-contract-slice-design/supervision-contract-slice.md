# D9c supervision contract slice

Bounded design and wiring from reviewed `agent_supervisor.py` baseline at `7be7f51`. No live proof. No launch.

## Scope (this slice)

1. **Complete-tree observe-only attribution** on Darwin via drv-token daemon association + builder ppid descent.
2. **Goal 0020 no-output hard cap 1200s** enforced only through a D9c-specific wrapper (baseline unchanged).
3. **Check-failure preservation** via allowlisted copy + schema `manifest.sha256` + fail-closed pre-launch.

## Darwin observe-only association (042300Z fact pattern)

On Darwin, **nix-daemon is not a PPID child of nix-build**. Realistic fixture:

| PID | PPID | PGID | Role |
|-----|------|------|------|
| 5000 | 4999 | 5000 | owned nix-build client |
| 5100 | **1** | 5100 | nix-daemon (externally parented) |
| 5101 | 5100 | 5100 | builder shell under daemon |
| 5102 | 5101 | 5100 | compiler under builder |

**Association mechanism (observe-only):**

1. Sample `ps` rows for owned client PGID members.
2. Identify daemon **candidates** where `comm ∈ {nix,nix-daemon,nix-*}` and drv/store token appears in `args`.
3. **Never** treat token match alone as permission to signal; candidates are for observation only.
4. If **>1** candidate → `REFUSED` (`same_drv_ambiguity`, `decoy_detected`).
5. If daemon candidate has `ppid == client_pid` → `REFUSED` (unrealistic Darwin model).
6. If exactly **one** candidate → add daemon + ppid-descendant builders to complete tree.
7. **Cancellation:** `signal_pids` ⊆ client PGID only; external daemon/builder PIDs never signaled.

## Characterization tests

`tests/provenance/test_d9c_supervision_contract_characterization.py`

| Phase | Pass | Fail | Notes |
|-------|------|------|-------|
| Design (preserved) | 12 | 5 | red output in `red-test-output.txt` |
| Post-wiring | **17** | **0** | assertions unchanged |

Additional unit coverage: `tests/foundation/test_supervisor_complete_tree_cap.py` (6 tests).

## Wiring delivered

- `scripts/d9c_supervision_contract.py` — D9c wrapper, 1200s default, `complete_tree` cap
- `scripts/nix_tree_attribution.py` — observe-only Darwin association + observer factory
- `scripts/d9c_check_preservation.py` — pre-launch `manifest.sha256` fail-closed
- `scripts/agent_supervisor.py` — optional `process_cap_metric` / `process_cap_observer`; default `client_pgid_only` unchanged

## Hard false

launch / live-proof / fix / retry / wire20 / D9c build

## Next gate

Fresh adversarial review: **Is D9c launch permitted?** (Expected: false until supervised live attempt.)
