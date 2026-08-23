<!-- SPDX-License-Identifier: Apache-2.0 -->
# 107000Z capture abort record

## Classification (FACT)

Supervision failure abort — not a capture semantic outcome. H2010 ord=1
falsifier unevaluated.

## Attempt 1 supervision (FACT)

- Script: `supervise_nix_build.py` (`d604afa5…`)
- Start: 2026-08-23T08:28:57Z
- Supervisor python pid: **31207**
- Nix build child pid: **31218** (wrapper header logs this as `pid=31218`)
- Configured: `no_output=1200s`, `wall=14400s`, offline, `--max-jobs 1`
- Last heartbeat: 2026-08-23T11:34:55Z (wrapper + supervise.stdout)
- Operator SIGTERM to supervisor **31207**: ~2026-08-23T12:18:49Z exit 143
- Orphaned nix child **31218** reparented to PID 1; operator exact-pid cleanup
- Footer `done exit=…` **never written** — supervisor did not complete shutdown
- Silence after last heartbeat: 2634s (> 1200s cap; cap not enforced)

## Attempt 2 unauthorized (FACT)

Distinct from attempt 1. Unauthorized resume at 2026-08-23T12:19:37Z:
supervisor python **47855**, nix child **47861**. Terminated ~9s later
(~2026-08-23T12:19:46Z, exit 143). Not a capture realization. Wrapper log
truncated at start line only.

## Preserved artifacts (FACT)

- `nix-build.attempt1.log` (59692 bytes, `e5fa5e18…`)
- `wrapper.attempt1.log` (10910 bytes, `5adef5ba…`)
- Incomplete outs: `fs0w5p55…` (capture), `pxnbg7z82…` (semantic wire)
- No `--rebuild`
