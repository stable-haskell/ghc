<!-- SPDX-License-Identifier: Apache-2.0 -->
# Host preflight (082400Z)

Recorded before wiring. **Do not claim a fully idle host.**

## Standing authorization (FACT)

AGENTS.md item 14 (commit `736c489`): Goal 0020 supervised capture retries
standing operator-authorized. Live helper `b8c58f6f…` (081200Z package-env +
070800Z rts + 060700Z cross-store).

## Preflight facts (FACT — coordinator sample ~17:23 KST / 08:23 UTC)

| Check | Result |
|-------|--------|
| Load averages | **12.16 / 11.65 / 10.30** |
| Runnable processes | **10** (`hw.ncpu`) |
| Idle CPU | **not sampled** (load elevated vs prior wires) |
| 28-loop burner group | **absent** |
| Existing capture / supervise | **absent** |
| Old PPID-1 processes | **44488** and **47476** remain (~50% CPU each at sample) |
| Fully idle host | **not claimed** |

## Caps

`wall=14400s`, `no_output=3600s`, `--max-jobs 1`, `--cores 4`, offline.
No `--rebuild`.
