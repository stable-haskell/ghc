# Minimum implementation proposal (revision 3)

**Scope:** close red design tests in `tests/provenance/test_d9c_bounded_sampler_design.py` via `scripts/nix_tree_attribution.py` only.

## New / revised symbols

| Symbol | Role |
|--------|------|
| `select_complete_tree_from_topology(...)` | client PGID + daemon descendant ppid walk |
| `revalidate_daemon_identity(...)` | args row vs topology row vs prior |
| `sample_ps_rows_bounded` | steps 1–8 including topology snapshot |
| `observe_nix_build_tree_bounded` | uses normalized comm; complete tree from merged rows |
| `parse_bounded_topology_line` | uid/lstart topology parser |

## Wiring

`make_complete_tree_process_cap_observer` → `sample_ps_rows_bounded` → `observe_nix_build_tree_bounded`.

## Revision 3 addition

Step 5 topology snapshot is **required** for external builder-tree coverage; revision 2 steps alone are insufficient.
