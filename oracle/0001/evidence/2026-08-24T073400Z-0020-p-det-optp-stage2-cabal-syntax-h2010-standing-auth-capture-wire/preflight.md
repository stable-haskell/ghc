<!-- SPDX-License-Identifier: Apache-2.0 -->
# Host preflight (073400Z)

Recorded before wiring. **Do not claim a fully idle host.**

## Standing authorization (FACT)

AGENTS.md item 14 (commit `736c489`): Goal 0020 supervised capture retries
standing operator-authorized. Live helper `e7282a3d…` (070800Z rts race fix +
060700Z cross-store semantic).

## Preflight facts (FACT — operator report at ~16:33 KST)

| Check | Result |
|-------|--------|
| Load averages | **4.44 / 5.94 / 8.10** |
| Runnable processes | **5** |
| Idle CPU | **57%** |
| 28-loop burner group | **absent** |
| Existing capture / supervise | **absent** |
| Old PPID-1 one-core processes | **44488** and **47476** remain |
| Fully idle host | **not claimed** |

## Coordinator corroboration (FACT — ~16:34 KST)

- `hw.ncpu=10`
- Load sample **4.11 / 5.56 / 7.81**
- PPID-1 **44488** `fuzz_apple_postauth`; **47476** `/tmp/test_ws_rt_asan`
  (sample showed ~97% CPU each at wire setup — heavier than operator ~one-core
  report; preflight operator facts preserved)
- No capture/supervise argv; no 28-loop burner pattern

## Caps

`wall=14400s`, `no_output=3600s`, `--max-jobs 1`, `--cores 4`, offline.
