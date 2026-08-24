<!-- SPDX-License-Identifier: Apache-2.0 -->
# Orphan cleanup record (063400Z)

## Supervise exit (FACT)

Supervisor python **45871**, nix child **45872** (`pgid=45872`).
`supervise.stdout`: `done exit=1 stop=None wall=1215.0s … child_pid=45872`.

Caps unused (`no_output=3600`, `wall=14400`). Normal nix failure exit — not
operator SIGTERM.

## Post-exit verification (FACT)

2026-08-24T06:56Z+ (post-restore check):

- PIDs **45871** / **45872**: absent
- No `nix build` / `supervise_nix_build` / `native-ghc-capture` processes
- No capture orphans reparented to PID 1 from this attempt

`agent_supervisor` process-group cleanup path used; no operator pid kill
required for this wire.

## Unrelated PPID-1 (FACT — preflight carry-forward)

Pids **44488** (`fuzz_apple_postauth`) and **47476** (`/tmp/test_ws_rt_asan`)
remain PPID-1 one-core loaders. Recorded in preflight; **not** killed; **not**
children of this capture.
