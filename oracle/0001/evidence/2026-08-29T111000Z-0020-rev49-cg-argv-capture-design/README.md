<!-- SPDX-License-Identifier: Apache-2.0 -->
# Rev49 ComponentsGraph argv capture design (111000Z)

Closes `evidence_gap_live_stage1_componentsgraph_argv` with the **smallest**
opt-in hook inside existing `optp_out_stable.py`.

## Behavior

- Off unless `GHC_JVM_OPTP_CG_ARGV_CAPTURE=1`
- Fires only for stage1 + `Distribution.Backpack.ComponentsGraph` markers
- Writes `post_rewrite_argv` and rewritten rsp **contents** under capture dir
- Flake `optpCgArgvCaptureBuild=false` by default

## Not included

Daemon PID attribution, generic logger, new flag families, broad telemetry, AC6 fix.

## Next

Independent design review. Heavy build only under Rule 14 after ACCEPT + package.
