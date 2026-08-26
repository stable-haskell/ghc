<!-- SPDX-License-Identifier: Apache-2.0 -->
# Wire-19-shaped check rebuild semantics (Rev47 / 170000Z)

Host Nix check mode for drv `4q5aj1ps…`. Baseline valid out
`rrrvffhf…` must remain; no GC.

## Supported form (used)

```text
nix-build /nix/store/4q5aj1ps08fs65r8pgq6d52lf8jsgjzc-ghc-jvm-native-oracle-9.14.drv \
  --check --max-jobs 1 --cores 4 --option substitute false \
  -o .cache/native-ghc-standing-auth-rev47-check
```

**NOT wire 20.** Standing auth from 163500Z success review only.

## Supervisor heartbeat vs no-output cap

`wrapper.log` heartbeats are **reporting only**. For the live 170000Z
supervisor PID, pre-fix heartbeats used `silent=` equal to wall time (defect).
**No-output enforcement** is solely `run_supervised()` tracking combined log
byte growth (`no_output_seconds=3600`). See `MONITORING-NOTES.md`.

## Insufficient outcome

If the run reuses the existing output without `checking outputs of …` and
actual rebuild work, record **insufficient** — do not claim reproducibility.
