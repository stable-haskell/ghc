<!-- SPDX-License-Identifier: Apache-2.0 -->
# Orphan cleanup record (073400Z)

## Supervise exit (FACT)

Supervisor python **75384**, nix child **75385**.
`supervise.stdout`: `done exit=1 stop=None wall=1882.1s … child_pid=75385`.

Caps unused (`no_output=3600`, `wall=14400`). Normal nix failure exit — not
operator SIGTERM.

## Post-exit verification (FACT)

Post-restore check:

- PIDs **75384** / **75385**: absent
- No `nix build` / `supervise_nix_build` / `native-ghc-capture` processes
- No capture orphans reparented to PID 1 from this attempt

`agent_supervisor` process-group cleanup path used; no operator pid kill
required for this wire.

## Unrelated PPID-1 (FACT — preflight carry-forward)

Pids **44488** (`fuzz_apple_postauth`) and **47476** (`/tmp/test_ws_rt_asan`)
remain PPID-1 loaders. Recorded in preflight; **not** killed; **not**
children of this capture.
