<!-- SPDX-License-Identifier: Apache-2.0 -->
# Orphan cleanup record (110000Z retry)

## Retry attempt (FACT)

Supervisor python **11536**, nix child **11537** (pgid 11537).

`agent_supervisor.run_supervised` stopped with `stop_reason=no-output` at
2026-08-23T17:28:47Z. Footer records `child_pid=11537`.

## Post-stop verification (FACT)

2026-08-23T17:29Z: `pgrep` for `nix build` / `supervise_nix` matching capture
argv: **none**. `ps -p 11537`: **gone**.

No reparent-to-PID-1 orphan observed. No operator exact-pid cleanup required.

## Contrast with 107000Z attempt 1 (FACT)

107000Z: blocking readline bypassed cap; operator SIGTERM to supervisor 31207;
nix child 31218 orphaned. 110000Z: cap enforced internally; child reaped by
supervisor shutdown path.
