<!-- SPDX-License-Identifier: Apache-2.0 -->
# Clean-host preflight (044400Z)

Recorded at capture start. **Do not claim a fully idle host.**

## Operator authorization (FACT)

Fresh operator authorization from HEAD `9cec6e0` for exactly one H2010 capture
retry after clean-host preflight. Operator states prior 28-loop VNC burner
cleanup is done and authorizes continuing.

## Preflight facts (FACT — operator report + coordinator observation)

| Check | Result |
|-------|--------|
| Prior 28-loop `zw3rk/vnc` burner groups | **absent** |
| Runnable processes (two samples) | **7–8** |
| Idle CPU trend (10 logical CPUs) | improving **20% → 45%** |
| Load averages (decaying/noisy) | operator: **14.02 / 12.97 / 35.42**; coordinator sample at start: **18.15 / 14.37 / 34.29** |
| Old unrelated PPID-1 VNC processes | **two** one-core processes remain |
| Fully idle host | **not claimed** |

## Coordinator observation at start (FACT)

- `hw.ncpu=10`
- Sample PPID-1 VNC: pid **44488** (`fuzz_apple_postauth`, etime ≈2d16h, ~66% CPU)
- No `while :; do :; done` burner pattern matched at preflight
- No capture argv running before start

## Policy

This retry proceeds under **improved but not fully idle** host conditions per
operator waiver. Wall/no-output caps unchanged: 14400s / 3600s.
