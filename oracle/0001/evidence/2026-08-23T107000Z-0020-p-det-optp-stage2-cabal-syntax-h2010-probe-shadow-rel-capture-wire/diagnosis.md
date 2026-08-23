<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 capture — supervision failure diagnosis (107000Z)

## Verdict (FACT)

Supervised capture drv **aborted** before stage2-host Cabal-syntax. H2010 ord=1
falsifier **unevaluated**. Root cause: **supervision defect**, not helper
semantics.

## Timeline (FACT)

| Event | UTC | JST (UTC+9) |
|-------|-----|-------------|
| Supervise start (python 31207; nix child 31218) | 2026-08-23T08:28:57Z | 2026-08-23T17:28:57 |
| Last wrapper/supervise.stdout heartbeat | 2026-08-23T11:34:55Z | 2026-08-23T20:34:55 |
| External SIGTERM to supervisor pid 31207 (exit 143) | ~2026-08-23T12:18:49Z | ~2026-08-23T21:18:49 |
| Wall from start | 13792s (~3h49m) | |
| Silence after last heartbeat | 2634s (~43.9m) | exceeds 1200s cap |

Configured caps: `no_output=1200s`, `wall=14400s`, `max_nproc=24`,
`max_log_bytes=2GiB`.

## Supervision defect (FACT)

`supervise_nix_build.py` uses blocking `proc.stdout.readline()`. Timeout and
heartbeat checks run only when `readline` returns. After the last nix log line
at ~11:34:55Z, `readline` blocked; heartbeats stopped and the 20-minute
no-output cap was **never enforced**. Nix child **31218** continued until
operator SIGTERM to supervisor python **31207**.

Supervisor shutdown did **not** reap nix child 31218; it was observed
reparented to PID 1. Operator terminated 31218 and exact descendants by pid
(see `orphan-cleanup.md`). **Do not infer `killpg` succeeded.**

Reference implementation: `scripts/agent_supervisor.py` polls with
`poll_seconds` and enforces no-output without blocking on stdout.

## Build path reached (FACT)

- Capture drv: `3pjx2lcdpwpf3w6b2hhzyix2jq6hwnjm-ghc-jvm-native-oracle-9.14.drv`
- Incomplete capture out: `fs0w5p55qhp8q398hlvng739mp38zvjg-ghc-jvm-native-oracle-9.14`
- Semantic wire incomplete out preserved: `pxnbg7z82…`
- Last nix log: stage1 `unix-2.8.8.0` build (no stage2, no OptP capture lines)
- `h2010_stage2_host_cabal_syntax_reached`: false
- `h2010_falsifier_evaluated`: false

## Recipe hygiene (FACT)

Live `flake.nix` and `nix/native-ghc.nix` restored from `prev_*` post-abort.
Helper `594d9b63…` retained. No `--rebuild` on any incomplete out.

## Unknowns

- Whether capture ord=1 would name the gate under a correct supervisor
