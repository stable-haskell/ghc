<!-- SPDX-License-Identifier: Apache-2.0 -->
# Supervision breach — infrastructure-invalid (095500Z wire 4)

**Verdict:** attempt **invalid**; H2010 ord=1 gate **unevaluated**.

## Facts

| Field | Value |
|-------|--------|
| Launch | `nohup python3 …/supervise_nix_build.py >> supervise.stdout 2>&1 &` |
| Supervisor PID | **32633** (absent post-breach) |
| Nix child PID/PGID | **32638** (orphaned under **PPID 1**) |
| Last log line | `child_started` only — **no heartbeat** |
| stderr preserved | **84392** bytes (`nix-build.stderr.log`) |
| Operator action | SIGTERM to PGID **32638** at ~19:05 KST |
| Planned drv | `k8js30km9ndvqkba9sxlrqrriz24cy2h-ghc-jvm-native-oracle-9.14.drv` |
| Out-link | absent (no complete out) |

## Root cause

Shell-backgrounding the Python supervisor (`&`) detached it from the Cursor
session; the supervisor exited while Nix continued unsupervised. This violates
AGENTS.md item 9 and invalidates the attempt before semantic evaluation.

## Remediation (required before next attempt)

Run `supervise_nix_build.py` as the **foreground** command of a Cursor-managed
background shell task (`block_until_ms=0`), never `nohup … &`. After **≥60s**,
verify: supervisor alive; Nix **PPID == supervisor**; heartbeat and log growth.
