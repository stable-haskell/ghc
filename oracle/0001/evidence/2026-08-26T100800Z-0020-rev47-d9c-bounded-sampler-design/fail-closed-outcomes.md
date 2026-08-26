# Fail-closed sampler outcomes (design, revision 3)

Classification occurs **inside** `sample_ps_rows_bounded` from subprocess snapshots.

| Condition | `worst_state` | Flags |
|-----------|---------------|-------|
| Nix candidate missing at args query | UNAVAILABLE | disappearance |
| Associated daemon missing from topology snapshot | UNAVAILABLE | disappearance |
| Required fields missing / topology parse incomplete | ERROR | partial topology |
| Multiple drv-token daemon candidates | REFUSED | ambiguity |
| `lstart` / normalized `comm` / `uid` mismatch (prior or args↔topology) | REFUSED | `pid_reuse_detected` |
| Successful sample | OK | rows + trace populated |

Observe-only cancel: `signal_pids` ⊆ client PGID only.
