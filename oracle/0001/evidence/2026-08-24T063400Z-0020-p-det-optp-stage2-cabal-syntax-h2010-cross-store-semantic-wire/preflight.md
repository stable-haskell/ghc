<!-- SPDX-License-Identifier: Apache-2.0 -->
# Host preflight (063400Z)

Recorded before wiring. **Do not claim a fully idle host.**

## Operator authorization (FACT)

Fresh operator authorization from HEAD `84487ec` for exactly one supervised
NEW-drv production H2010 wire of live helper `2c780da1…` (060700Z cross-store
semantic). Capture enabled only for the temporary `native-ghc-capture-…`
package so stage2-host Cabal-syntax ord=1 traces are visible. Continue
naturally if the gate passes. No `--rebuild`.

## Preflight facts (FACT — operator report at ~15:32 KST)

| Check | Result |
|-------|--------|
| Load averages | **4.87 / 6.89 / 9.17** |
| Runnable processes | **8** |
| Idle CPU | **13.64%** |
| 28-loop burner group | **absent** |
| Existing capture / supervise | **absent** |
| Old PPID-1 one-core processes | **44488** and **47476** remain |
| Fully idle host | **not claimed** |

## Coordinator corroboration (FACT)

- `hw.ncpu=10`
- At evidence setup (~15:34 KST): load sample **7.42 / 7.05 / 8.95**
- PPID-1: pid **44488** `fuzz_apple_postauth` (~80% CPU, etime multi-day);
  pid **47476** `/tmp/test_ws_rt_asan` (~80% CPU, etime multi-day)
- No `while :; do :; done` burner pattern; no capture argv

## Caps

`wall=14400s`, `no_output=3600s`, `--max-jobs 1`, `--cores 4`, offline.
