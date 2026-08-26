# Bounded targeted ps sampler (design, revision 3)

Addresses 094600Z **P2-01** and the **complete-tree external builder blocker** missed by revision 2.

## Problem (revision 2 gap)

Revision 2 discovered the external daemon via comm discovery and per-PID args queries, and collected owned client PGID members via `ps -g`. It never discovered **daemon descendants outside the client PGID** (e.g. bash/clang under daemon 5100). `peak_nproc_complete_tree` therefore omitted the builder subtree.

## Return type

`sample_ps_rows_bounded(client_pid, drv_token=None, *, prior_identities=None) -> BoundedSampleResult`

`ProcessIdentitySnapshot(pid, lstart, normalized_comm, uid)` — all three fields required for revalidation.

## Normative field bundles

| Purpose | `-o` value | includes `args=` |
|---------|------------|------------------|
| Nix comm discovery | `pid=,comm=` | no |
| Owned-client identity | `pid=,ppid=,pgid=,uid=,lstart=,comm=,args=` | yes |
| Process-group scan | `pid=,ppid=,pgid=,uid=,lstart=,comm=` | no |
| Nix candidate args (token association) | `pid=,ppid=,pgid=,uid=,lstart=,comm=,args=` | yes |
| **System topology snapshot** | `pid=,ppid=,pgid=,uid=,lstart=,comm=` | **no** |

Never invoke `ps -ax` with `args=`.

## Steps

1. **Comm discovery** — `ps -ax -o pid=,comm=`; keep Nix candidates via `normalize_nix_comm`.
2. **Owned client** — `ps -p <client_pid> -o …,args=`; yield `client_pgid`.
3. **Client PG scan** — `ps -g <client_pgid> -o …` (no args).
4. **Nix candidate args** — `ps -p <pid> -o …,args=` for each comm-discovered Nix PID (not client if already queried). Token association selects **at most one** associated daemon; ambiguity → REFUSED.
5. **Topology snapshot** — `ps -ax -o pid=,ppid=,pgid=,uid=,lstart=,comm=` (no args).
6. **Daemon revalidation** — compare associated daemon identity (`lstart`, normalized `comm`, `uid`) between step 4 row and step 5 topology row; mismatch → REFUSED / `pid_reuse_detected`. Missing daemon in topology → UNAVAILABLE.
7. **In-memory selection** from topology:
   - rows in owned client `pgid`;
   - rows recursively reachable as descendants of the associated daemon PID (ppid walk).
8. **Merge rows** — args from steps 2/4 for client and Nix candidates; topology-only rows (empty args) for external builder descendants. **Do not** query args for builder PIDs.

Cross-poll `prior_identities`: same three-field check during steps 4–6.

## Discovery trace (normative, tested)

```json
{
  "step_1_command": ["ps", "-ax", "-o", "pid=,comm="],
  "nix_candidates": [{"pid": 5100, "normalized_comm": "nix-daemon"}],
  "step_2_client_pgid": 5000,
  "step_3_command": ["ps", "-g", "5000", "-o", "pid=,ppid=,pgid=,uid=,lstart=,comm="],
  "step_4_nix_args_pids": [5100],
  "step_5_topology_command": ["ps", "-ax", "-o", "pid=,ppid=,pgid=,uid=,lstart=,comm="],
  "associated_daemon_pid": 5100,
  "daemon_descendant_pids": [5101, 5102],
  "complete_tree_pids": [5000, 5100, 5101, 5102]
}
```

## Observer integration

`make_complete_tree_process_cap_observer` → `sample_ps_rows_bounded` → `observe_nix_build_tree_bounded`.

Complete-tree count must include external daemon builder descendants from topology selection.

## Invariants

- No system-wide args capture.
- External daemon/builder PIDs ∈ `complete_tree_pids` / `external_pids`; never ∈ `signal_pids`.
