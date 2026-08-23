<!-- SPDX-License-Identifier: Apache-2.0 -->
# Orphan cleanup record (107000Z)

## Attempt 1 (FACT)

Operator sent SIGTERM to **supervisor python pid 31207** (~2026-08-23T12:18:49Z).

The nix build **child pid 31218** (logged in `wrapper.attempt1.log` header as
`pid=31218` because `supervise_nix_build.py` records `Popen` pid, not the
python supervisor) was **not reaped** by supervisor shutdown. It was observed
**reparented to PID 1**. Operator then terminated **31218** and its exact
descendants by pid.

**Do not infer `killpg` succeeded.** The evidence script calls `killpg` on the
nix child pid in some paths, but external SIGTERM to the supervisor left 31218
orphaned; operator cleanup was required.

## Attempt 2 unauthorized (FACT)

Seconds-old unauthorized retry: supervisor python **47855**, nix child
**47861** (wrapper header `pid=47861`). Also terminated by operator SIGTERM
(~2026-08-23T12:19:46Z). Not a capture realization. Distinct from attempt 1.

## Nix sandbox (FACT)

Build log sandbox id `nix-31262-3541615393` (nix-daemon builder context during
attempt 1). Distinct from supervisor 31207 / nix child 31218.

## Post-cleanup verification (FACT)

2026-08-23T12:20Z: no `nix build` or `supervise_nix` processes matching capture
argv remain.

## Requirement for retry (INFERENCE)

Future capture supervise must use `scripts/agent_supervisor.py` or equivalent
non-blocking poll with **verified** descendant reap before declaring done.
