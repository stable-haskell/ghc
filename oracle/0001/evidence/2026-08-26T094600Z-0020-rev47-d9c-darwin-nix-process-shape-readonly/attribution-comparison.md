# Comparison with `scripts/nix_tree_attribution.py`

**Baseline:** `88a2507` (read-only; no code changes)

## `_daemon_comm(comm)` vs observed idle daemon

| Field | Attribution expects | Observed (PID 98479) |
|-------|---------------------|----------------------|
| `comm` match | `nix`, `nix-daemon`, or `nix-*` prefix | Store path `/nix/store/.../bin/nix-daemon` |
| `_daemon_comm` result | would match if comm were `nix-daemon` | **false** — path comm does not match helper |
| `ppid` | externally parented on Darwin (`ppid != client_pid`) | **1** (launchd) — consistent with 173000Z fixture |
| `pgid` | daemon in own session | **98479** (equals pid) |
| `uid` | not used in attribution | **0** (root) |
| `lstart` | not used in attribution | available (`Wed 26 Aug 11:10:23 2026`) |
| `args` drv token | `_token_daemon_candidates` requires drv substring in `args` | **absent** (argv is bare daemon binary path only) |

## Inference (not live proof)

1. **Idle daemon shape** matches externally-parented Darwin model (`ppid=1`).
2. **Current attribution comm filter would not classify** the observed idle daemon row without extending comm normalization (e.g. basename/suffix match).
3. **Drv-token association is unavailable at idle** — no drv token in daemon argv; live supervised `nix-build --check` would still need an active client plus builder argv sampling to test token-bearing candidates.

## Active builder

**UNAVAILABLE** — no `nix-build` client discovered at sample time. Complete-tree builder descent not observable.
